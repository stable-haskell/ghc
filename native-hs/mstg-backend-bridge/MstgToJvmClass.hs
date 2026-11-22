-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ to JVM codegen bridge: direct @MstgModule -> ClassFile@.
--
-- Optimized ('jvm25Profile') 'MstgModule' programs lower through
-- 'toJstgDoc' (every managed node returns to valid base-subset JSTG)
-- into a self-contained JVM @ClassFile v69@ (Java 25) emitter with
-- @StackMapTable@ frames. The supported subset is fail-closed:
-- scalar integer kernels (literals, @Int#@ primops, @case@ on literals,
-- strict @let@ locals, top-level recursion), nullary\/field
-- constructors lowered to synthetic @bridge\/rt@ data classes, and
-- @DataAlt@ dispatch via @instanceof@. Anything else is refused with a
-- named reason. Zero @java@ calls at compile time ('INV-COMP-006'):
-- output is verified two ways, first structurally in
-- pure Haskell (magic, version, constant pool, @StackMapTable@
-- presence), then live with @javap -v -c@ and @java -cp@ execution.
module MstgToJvmClass
  ( JvmProgram (..)
  , jvmCompileDoc
  , mstgToJvmProgram
  , jvmAssembleJar
  , jvmClassBytes
  , hasStackMapTable
  , jvmMainClassName
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Char (isAlphaNum, ord)
import Data.List (nub, sortOn)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Jstg.Ast
import JarWriter (writeJar)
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
-- @main@, which prints the integer result.
jvmCompileDoc :: AstDoc -> String -> [Integer] -> Either String JvmProgram
jvmCompileDoc doc entry args = do
  classes <- compileModule doc entry args
  Right (JvmProgram (jvmMainClassName doc) classes)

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

-- Verification types tracked by the compiler.
data VType = VInt | VRef deriving (Eq, Show)

-- Raw JVM opcodes used by the emitter (operands resolved to pool
-- indices or relative labels before layout).
data Op
  = OLabel String
  | OGoto String
  | OIfNe String | OIfEq String
  | OIfNull String | OIfNonNull String
  | OIfIcmp EqKind String
  | OLoadInt Int | OStoreInt Int
  | OLoadRef Int | OStoreRef Int
  | OConstInt Int
  | OLdcInt Int
  | OIAdd | OISub | OIMul | OIDiv | OIRem | OINeg
  | OSwap | OPop | ODup
  | OGetStatic String String String
  | OInvokeStatic String String String
  | OInvokeVirtual String String String
  | OInvokeSpecial String String String
  | OGetField String String String
  | ONew String | OCheckCast String | OInstanceOf String
  | ONull
  | OPutField String String String
  | OAReturn | OIReturn | OReturn
  deriving (Eq, Show)

data EqKind = KEq | KNe | KLt | KLe | KGe | KGl deriving (Eq, Show)

-- Constant pool entries.
data Cp
  = CpUtf8 String
  | CpInt Int
  | CpClass Int
  | CpString Int
  | CpNameAndType Int Int
  | CpFieldref Int Int
  | CpMethodref Int Int
  deriving (Eq, Ord, Show)

-- Pool builder: interned entries plus index assignment.
newtype Pool = Pool { unPool :: Map.Map Cp Int } deriving (Show)

emptyPool :: Pool
emptyPool = Pool Map.empty

intern :: Cp -> Pool -> (Int, Pool)
intern entry (Pool mapping) = case Map.lookup entry mapping of
  Just idx -> (idx, Pool mapping)
  Nothing -> let idx = Map.size mapping + 1 in (idx, Pool (Map.insert entry idx mapping))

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

-- Assembled method: code ops plus locals and stack depth info.
data AsmMethod = AsmMethod
  { amName :: String
  , amDesc :: String
  , amAccess :: Int
  , amMaxLocals :: Int
  , amLocals :: [VType]
  , amOps :: [Op]
  } deriving (Show)

-- ---------------------------------------------------------------------------
-- Instruction encoding
-- ---------------------------------------------------------------------------

-- One laid-out chunk: optional label, bytes (branches carry a zero
-- placeholder patched after layout), stack delta, and branch targets.
data Chunk = Chunk
  { chunkLabel :: Maybe String
  , chunkBytes :: [Word8]
  , chunkDelta :: Int
  , chunkTargets :: [String]
  , chunkFalls :: Bool
  } deriving (Show)

-- Count single-word argument slots in a method descriptor.
descArgCount :: String -> Int
descArgCount desc = count (takeWhile (/= ')') (drop 1 desc))
  where
    count [] = 0
    count ('L' : rest) = 1 + count (drop 1 (dropWhile (/= ';') rest))
    count ('[' : rest) = count (dropWhile (== '[') rest)
    count (_ : rest) = 1 + count rest

descReturnsValue :: String -> Bool
descReturnsValue desc = case dropWhile (/= ')') desc of
  (')' : 'V' : _) -> False
  _ -> True

encodeOp :: Op -> Pool -> Either String (Chunk, Pool)
encodeOp op pool = case op of
  OLabel name -> Right (Chunk (Just name) [] 0 [] True, pool)
  OGoto target -> Right (Chunk Nothing [0xA7, 0, 0] 0 [target] False, pool)
  OIfNe target -> Right (Chunk Nothing [0x9A, 0, 0] (-1) [target] True, pool)
  OIfEq target -> Right (Chunk Nothing [0x99, 0, 0] (-1) [target] True, pool)
  OIfNull target -> Right (Chunk Nothing [0xC6, 0, 0] (-1) [target] True, pool)
  OIfNonNull target -> Right (Chunk Nothing [0xC7, 0, 0] (-1) [target] True, pool)
  OIfIcmp kind target ->
    let opcode = case kind of
          KEq -> 0x9F
          KNe -> 0xA0
          KLt -> 0xA1
          KGe -> 0xA2
          KGl -> 0xA3
          KLe -> 0xA4
    in Right (Chunk Nothing [opcode, 0, 0] (-2) [target] True, pool)
  OLoadInt slot -> Right (Chunk Nothing (shortOrWide 0x1A 0x15 slot) 1 [] True, pool)
  OStoreInt slot -> Right (Chunk Nothing (shortOrWide 0x3B 0x36 slot) (-1) [] True, pool)
  OLoadRef slot -> Right (Chunk Nothing (shortOrWide 0x2A 0x19 slot) 1 [] True, pool)
  OStoreRef slot -> Right (Chunk Nothing (shortOrWide 0x4B 0x3A slot) (-1) [] True, pool)
  OConstInt n
    | n == -1 -> Right (Chunk Nothing [0x02] 1 [] True, pool)
    | n >= 0 && n <= 5 -> Right (Chunk Nothing [0x03 + fromIntegral n] 1 [] True, pool)
    | n >= -128 && n <= 127 ->
        Right (Chunk Nothing [0x10, fromIntegral (n `mod` 256)] 1 [] True, pool)
    | n >= -32768 && n <= 32767 ->
        Right (Chunk Nothing [0x11, fromIntegral ((n `shiftR` 8) .&. 0xFF)
                             , fromIntegral (n .&. 0xFF)] 1 [] True, pool)
    | otherwise -> encodeOp (OLdcInt n) pool
  OLdcInt n -> do
    let (utfIdx, pool1) = intern (CpInt n) pool
    if utfIdx > 255
      then Left "jvm-bridge refuses: constant pool index overflow on ldc"
      else Right (Chunk Nothing [0x12, fromIntegral utfIdx] 1 [] True, pool1)
  OIAdd -> Right (Chunk Nothing [0x60] (-1) [] True, pool)
  OISub -> Right (Chunk Nothing [0x64] (-1) [] True, pool)
  OIMul -> Right (Chunk Nothing [0x68] (-1) [] True, pool)
  OIDiv -> Right (Chunk Nothing [0x6C] (-1) [] True, pool)
  OIRem -> Right (Chunk Nothing [0x70] (-1) [] True, pool)
  OINeg -> Right (Chunk Nothing [0x74] 0 [] True, pool)
  OSwap -> Right (Chunk Nothing [0x5F] 0 [] True, pool)
  OPop -> Right (Chunk Nothing [0x57] (-1) [] True, pool)
  ODup -> Right (Chunk Nothing [0x59] 1 [] True, pool)
  OGetStatic owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB2 owner name desc pool
    Right (Chunk Nothing bytes 1 [] True, pool1)
  OInvokeStatic owner name desc -> do
    (bytes, pool1) <- methodRef 0xB8 owner name desc pool
    let delta = (if descReturnsValue desc then 1 else 0) - descArgCount desc
    Right (Chunk Nothing bytes delta [] True, pool1)
  OInvokeVirtual owner name desc -> do
    (bytes, pool1) <- methodRef 0xB6 owner name desc pool
    let delta = (if descReturnsValue desc then 1 else 0) - descArgCount desc - 1
    Right (Chunk Nothing bytes delta [] True, pool1)
  OInvokeSpecial owner name desc -> do
    (bytes, pool1) <- methodRef 0xB7 owner name desc pool
    let delta = (if descReturnsValue desc then 1 else 0) - descArgCount desc - 1
    Right (Chunk Nothing bytes delta [] True, pool1)
  OGetField owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB4 owner name desc pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  ONew cls -> do
    (bytes, pool1) <- classRef 0xBB cls pool
    Right (Chunk Nothing bytes 1 [] True, pool1)
  ONull -> Right (Chunk Nothing [0x01] 1 [] True, pool)
  OPutField owner name desc -> do
    (bytes, pool1) <- fieldRef 0xB5 owner name desc pool
    Right (Chunk Nothing bytes (-2) [] True, pool1)
  OCheckCast cls -> do
    (bytes, pool1) <- classRef 0xC0 cls pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  OInstanceOf cls -> do
    (bytes, pool1) <- classRef 0xC1 cls pool
    Right (Chunk Nothing bytes 0 [] True, pool1)
  OAReturn -> Right (Chunk Nothing [0xB0] (-1) [] False, pool)
  OIReturn -> Right (Chunk Nothing [0xAC] (-1) [] False, pool)
  OReturn -> Right (Chunk Nothing [0xB1] 0 [] False, pool)
  where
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
  OLoadRef _ -> (0, [VRef])
  OStoreRef _ -> (1, [])
  OConstInt _ -> (0, [VInt])
  OLdcInt _ -> (0, [VInt])
  OIAdd -> (2, [VInt])
  OISub -> (2, [VInt])
  OIMul -> (2, [VInt])
  OIDiv -> (2, [VInt])
  OIRem -> (2, [VInt])
  OINeg -> (1, [VInt])
  OSwap -> (2, [])
  OPop -> (1, [])
  ODup -> (1, [])
  OGetStatic _ _ desc -> (0, fieldType desc)
  OInvokeStatic _ _ desc -> (descArgCount desc, retType desc)
  OInvokeVirtual _ _ desc -> (1 + descArgCount desc, retType desc)
  OInvokeSpecial _ _ desc -> (1 + descArgCount desc, retType desc)
  OGetField _ _ desc -> (1, fieldType desc)
  OPutField _ _ _ -> (2, [])
  ONew _ -> (0, [VRef])
  OCheckCast _ -> (1, [VRef])
  OInstanceOf _ -> (1, [VInt])
  ONull -> (0, [VRef])
  OAReturn -> (1, [])
  OIReturn -> (1, [])
  OReturn -> (0, [])
  where
    fieldType "I" = [VInt]
    fieldType _ = [VRef]
    retType desc = case dropWhile (/= ')') desc of
      (')' : 'V' : _) -> []
      (')' : 'I' : _) -> [VInt]
      _ -> [VRef]

-- | Apply one op to the type stack.
applyOp :: Op -> [VType] -> Either String [VType]
applyOp OSwap stack = case stack of
  (a : b : rest) -> Right (b : a : rest)
  _ -> Left "jvm-bridge: stack underflow on swap"
applyOp ODup stack = case stack of
  (a : rest) -> Right (a : a : rest)
  _ -> Left "jvm-bridge: stack underflow on dup"
applyOp op stack =
  let (popped, pushed) = opEffect op
  in if length stack < popped
    then Left "jvm-bridge: stack underflow"
    else Right (pushed ++ drop popped stack)

-- | Lay out chunks, resolve branches, infer max stack, and collect
-- jump-target frames. Single linear pass: every jump target merges
-- identical stacks by construction of the compiler, while assigned
-- locals narrow to the intersection over all recorded incoming paths
-- (a slot bound on only one path is not definitely assigned after
-- the join, so the frame must not claim its type).
layoutMethod :: [(Op, Chunk)] -> Map.Map Int VType -> Either String ([Word8], Int, [(Int, [(Int, VType)], [VType])])
layoutMethod opChunks entryLive = do
  let chunks = map snd opChunks
      offsets = scanl (+) 0 (map (length . chunkBytes) chunks)
      labelOff = Map.fromList
        [(name, off) | (off, chunk) <- zip offsets chunks, Just name <- [chunkLabel chunk]]
      targets = nub (concatMap chunkTargets chunks)
  (code, maxDepth, frames) <- go labelOff targets offsets opChunks True [] entryLive 0 Map.empty
  let ordered = [(off, Map.toList live, stack) | (name, (live, stack)) <- Map.toList frames
                                               , Just off <- [Map.lookup name labelOff]]
  Right (code, maxDepth, ordered)
  where
    go _ _ _ [] _ _ _ maxDepth known = Right ([], maxDepth, known)
    go labelOff targets (off : rest) ((op, chunk) : more) reachable curStack curLive maxDepth known = do
      (cur1, live1, known0) <- labelMerge targets known (chunkLabel chunk) reachable curStack curLive
      after <- applyOp op cur1
      let assigned = markAssigned op live1
          maxDepth1 = max maxDepth (length after)
      known1 <- mergeTargets (chunkTargets chunk) after assigned known0
      patched <- patchChunk labelOff off chunk
      if chunkFalls chunk
        then do
          (rest_, md, k) <- go labelOff targets rest more True after assigned maxDepth1 known1
          Right (patched ++ rest_, md, k)
        else do
          case more of
            ((_, next) : _) -> case chunkLabel next of
              Just _ -> Right ()
              Nothing -> Left "jvm-bridge: unreachable code after non-falling chunk"
            [] -> Right ()
          (rest_, md, k) <- go labelOff targets rest more False [] Map.empty maxDepth1 known1
          Right (patched ++ rest_, md, k)
    go _ _ _ _ _ _ _ _ _ = Left "jvm-bridge: layout overrun"
    markAssigned (OStoreInt slot) live = Map.insert slot VInt live
    markAssigned (OStoreRef slot) live = Map.insert slot VRef live
    markAssigned _ live = live
    narrow old new = Map.intersection old new
    labelMerge _ known Nothing reachable curStack curLive
      | reachable = Right (curStack, curLive, known)
      | otherwise = Left "jvm-bridge: unreachable non-target code"
    labelMerge targets known (Just name) reachable curStack curLive
      | name `elem` targets = case Map.lookup name known of
          Just (wantLive, want)
            | reachable ->
                if want == curStack
                then let live = narrow wantLive curLive
                      in Right (curStack, live, Map.insert name (live, curStack) known)
                else Left ("jvm-bridge: inconsistent merge at " ++ name)
            | otherwise -> Right (want, wantLive, known)
          Nothing
            | reachable -> Right (curStack, curLive, known)
            | otherwise -> Left ("jvm-bridge: unreachable label " ++ name)
      | reachable = Right (curStack, curLive, known)
      | otherwise = Left ("jvm-bridge: unreachable non-target label " ++ name)
    mergeTargets [] _ _ known = Right known
    mergeTargets (t : ts) stack live known = case Map.lookup t known of
      Nothing -> mergeTargets ts stack live (Map.insert t (live, stack) known)
      Just (wantLive, want)
        | want == stack -> mergeTargets ts stack live (Map.insert t (narrow wantLive live, stack) known)
        | otherwise -> Left ("jvm-bridge: inconsistent branch merge at " ++ t)
    patchChunk _ _ chunk | null (chunkTargets chunk) = Right (chunkBytes chunk)
    patchChunk labelOff off chunk = case chunkTargets chunk of
      (target : _) -> case Map.lookup target labelOff of
        Nothing -> Left ("jvm-bridge: unknown label " ++ target)
        Just targetOff ->
          let delta = targetOff - off
          in if delta < -32768 || delta > 32767
            then Left ("jvm-bridge: branch out of range to " ++ target)
            else Right (take (length (chunkBytes chunk) - 2) (chunkBytes chunk)
              ++ [fromIntegral ((delta `shiftR` 8) .&. 0xFF), fromIntegral (delta .&. 0xFF)])
      [] -> Right (chunkBytes chunk)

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

-- | Assemble one method into a @method_info@: access, name, descriptor,
-- and one @Code@ attribute with max stack, max locals, code, and a
-- @StackMapTable@ of @full_frame@ entries.
assembleMethod :: AsmMethod -> Pool -> Either String ([Word8], Pool)
assembleMethod method pool = do
  let (nameIdx, pool0) = intern (CpUtf8 (amName method)) pool
      (descIdx, pool1) = intern (CpUtf8 (amDesc method)) pool0
  (opChunks, pool2) <- encodeOps (amOps method) pool1
  -- Entry-assigned slots: parameters (plus @this@ for instance
  -- methods such as @<init>@) occupy the leading slots.
  let isStatic = amAccess method .&. 0x0008 /= 0
      nEntry = descArgCount (amDesc method) + if isStatic then 0 else 1
      entryLive = Map.fromList (zip [0 ..] (take nEntry (amLocals method)))
  (code, maxStack, frames) <- layoutMethod opChunks entryLive
  (codeIdx, pool3) <- internUtf8 "Code" pool2
  (smtIdx, pool4) <- internUtf8 "StackMapTable" pool3
  (objIdx, pool5) <- internUtf8 "java/lang/Object" pool4
  let (objCls, pool6) = intern (CpClass objIdx) pool5
  frameBytes <- encodeFrames objCls frames
  let localsCount = amMaxLocals method
      attrBody = putU2 maxStack ++ putU2 localsCount
        ++ putU4 (length code) ++ code
        ++ putU2 0
        ++ putU2 (if null frames then 0 else 1)
        ++ (if null frames then []
            else putU2 smtIdx ++ putU4 (length frameBytes) ++ frameBytes)
  Right (putU2 (amAccess method)
    ++ putU2 nameIdx ++ putU2 descIdx
    ++ putU2 1
    ++ putU2 codeIdx ++ putU4 (length attrBody) ++ attrBody, pool6)

-- | Encode @full_frame@ entries sorted by offset. Locals stamping
-- uses the per-target liveness from layout: assigned slots carry
-- their static type, unassigned slots @top@ (tag @0x00@). Claiming a
-- type for a slot that is @top@ on some incoming path fails
-- verification, so frames must not over-approximate.
encodeFrames :: Int -> [(Int, [(Int, VType)], [VType])] -> Either String [Word8]
encodeFrames _ [] = Right []
encodeFrames objCls frames = do
  entries <- encodeEach (sortByOffset frames) (-1)
  Right (putU2 (length frames) ++ entries)
  where
    sortByOffset = sortOn (\(off, _, _) -> off)
    encodeEach [] _ = Right []
    encodeEach ((off, live, stack) : rest) prev = do
      let delta = off - prev - 1
      if delta < 0 || delta > 65535
        then Left "jvm-bridge: frame offset out of range"
        else do
          tailBytes <- encodeEach rest off
          let topSlot = if null live then -1 else maximum (map fst live)
              localEncs = [maybe [0x00] (encodeVType objCls) (lookup slot live) | slot <- [0 .. topSlot]]
          Right ([0xFF] ++ putU2 delta
            ++ putU2 (topSlot + 1)
            ++ concat localEncs
            ++ putU2 (length stack)
            ++ concatMap (encodeVType objCls) stack ++ tailBytes)
    encodeVType _ VInt = [0x01]
    encodeVType obj VRef = [0x07] ++ putU2 obj

internUtf8 :: String -> Pool -> Either String (Int, Pool)
internUtf8 text pool = Right (intern (CpUtf8 text) pool)

-- | Emit one constant pool entry body (without tag).
encodeCp :: Cp -> [Word8]
encodeCp entry = case entry of
  CpUtf8 text -> putU2 (length (putUtf8Body text)) ++ putUtf8Body text
  CpInt n -> putU4 (n `mod` 4294967296)
  CpClass idx -> putU2 idx
  CpString idx -> putU2 idx
  CpNameAndType name desc -> putU2 name ++ putU2 desc
  CpFieldref cls nat -> putU2 cls ++ putU2 nat
  CpMethodref cls nat -> putU2 cls ++ putU2 nat

cpTag :: Cp -> Word8
cpTag entry = case entry of
  CpUtf8 _ -> 1
  CpInt _ -> 3
  CpClass _ -> 7
  CpString _ -> 8
  CpNameAndType _ _ -> 12
  CpFieldref _ _ -> 9
  CpMethodref _ _ -> 10

-- | Serialize the pool: entries in index order.
encodePool :: Pool -> [Word8]
encodePool (Pool mapping) =
  putU2 (Map.size mapping + 1) ++ concatMap encodeIdx [1 .. Map.size mapping]
  where
    inverted = Map.fromList [(idx, entry) | (entry, idx) <- Map.toList mapping]
    encodeIdx idx = case Map.lookup idx inverted of
      Just entry -> [cpTag entry] ++ encodeCp entry
      Nothing -> []

-- | Assemble a complete @ClassFile v69@.
assembleClass :: String -> [(String, String)] -> [AsmMethod] -> Either String BS.ByteString
assembleClass clsName fields methods = do
  let pool0 = emptyPool
  (thisIdx, pool1) <- internUtf8 clsName pool0
  let (thisCls, pool2) = intern (CpClass thisIdx) pool1
  (superIdx, pool3) <- internUtf8 "java/lang/Object" pool2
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
emitFields :: [(String, String)] -> Pool -> Either String ([Word8], Pool)
emitFields [] pool = Right ([], pool)
emitFields ((name, desc) : rest) pool = do
  let (nIdx, pool1) = intern (CpUtf8 name) pool
      (dIdx, pool2) = intern (CpUtf8 desc) pool1
      bytes = putU2 0x0001 ++ putU2 nIdx ++ putU2 dIdx ++ putU2 0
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
  } deriving (Show)

-- | Compiler state: locals, tables, and fresh-name supply.
data CState = CState
  { csNextSlot :: Int
  , csNextLabel :: Int
  , csLocals :: Map.Map (String, Maybe Integer) (Int, VType)
  , csTops :: Map.Map String TopInfo
  , csCons :: Map.Map String ConInfo
  , csClass :: String
  } deriving (Show)

freshTemp :: VType -> CState -> (Int, CState)
freshTemp _ st =
  (csNextSlot st, st {csNextSlot = csNextSlot st + 1})

freshLabel :: String -> CState -> (String, CState)
freshLabel base st =
  (base ++ "$" ++ show (csNextLabel st), st {csNextLabel = csNextLabel st + 1})

allocLocal :: AstBinder -> VType -> CState -> Either String (Int, CState)
allocLocal binder vtype st =
  let ident = binderIdent binder
      key = (identName ident, identOrdinal ident)
      (slot, st1) = freshTemp vtype st
      st2 = st1 {csLocals = Map.insert key (slot, vtype) (csLocals st1)}
  in Right (slot, st2)

lookupLocal :: AstIdent -> CState -> Either String (Int, VType)
lookupLocal ident st =
  case Map.lookup (identName ident, identOrdinal ident) (csLocals st) of
    Just slot -> Right slot
    Nothing -> refuse ("unbound variable " ++ identName ident)

repType :: AstRep -> VType
repType rep = if repSpelling rep == "int" then VInt else VRef

vtypeDesc :: VType -> String
vtypeDesc VInt = "I"
vtypeDesc VRef = "Ljava/lang/Object;"

-- | Field descriptor for one constructor field type.
fieldDesc :: VType -> String
fieldDesc = vtypeDesc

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
          Right (Map.insert name (TopInfo desc paramTypes ret (length args)) table)
        _ -> refuse ("top-level non-closure binding " ++ name)
    headOrLifted [] = AstRep "lifted"
    headOrLifted (rep : _) = rep

-- | Compile one document plus entry\/args to class bytes. Returns
-- @[(binary-name, bytes)]@ with the main class first.
compileModule :: AstDoc -> String -> [Integer] -> Either String [(String, BS.ByteString)]
compileModule doc entry args = do
  cons <- buildCons (astConstructors doc)
  binds <- topBinds doc
  tops <- buildTops binds
  entryInfo <- case Map.lookup entry tops of
    Just info -> Right info
    Nothing -> refuse ("unknown entry binding " ++ entry)
  if tiRet entryInfo /= VInt
    then refuse ("entry " ++ entry ++ " does not return Int")
    else Right ()
  if tiArity entryInfo /= length args
    then refuse ("entry " ++ entry ++ " arity mismatch")
    else Right ()
  argInts <- mapM toInt32 args
  let clsName = jvmMainClassName doc
      st0 = CState 0 0 Map.empty tops cons clsName
  (methods, _) <- compileBinds binds clsName st0
  mainMethod <- compileMain clsName entry (tiDesc entryInfo) argInts
  mainBytes <- assembleClass clsName [] (methods ++ [mainMethod])
  dataBytes <- mapM (emitDataClass cons) [pair | pair@(_, info) <- Map.toList cons, ciClass info /= Nothing]
  Right ((clsName, mainBytes) : dataBytes)

-- | Emit a synthetic data class for one non-nullary constructor.
emitDataClass :: Map.Map String ConInfo -> (String, ConInfo) -> Either String (String, BS.ByteString)
emitDataClass _ (_, info) = case ciClass info of
  Nothing -> refuse "nullary constructor has no data class"
  Just cls -> do
    let fieldNames = ["f" ++ show i | i <- [0 .. length (ciFields info) - 1]]
        fieldDescs = map fieldDesc (ciFields info)
        fields = zip fieldNames fieldDescs
        ctorDesc = "(" ++ concatMap fieldDesc (ciFields info) ++ ")V"
        locals = VRef : ciFields info
        storeOps = concat
          [ [OLoadRef 0, loadParam (i + 1) vtype, OPutField cls name (fieldDesc vtype)]
          | (i, (name, vtype)) <- zip [0..] (zip fieldNames (ciFields info))
          ]
        ctor = AsmMethod "<init>" ctorDesc 0x0001 (length locals) locals
          ([OLoadRef 0, OInvokeSpecial "java/lang/Object" "<init>" "()V"]
            ++ storeOps ++ [OReturn])
    bytes <- assembleClass cls fields [ctor]
    Right (cls, bytes)
  where
    loadParam slot VInt = OLoadInt slot
    loadParam slot VRef = OLoadRef slot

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
  AstClosure _ _ _ args body typeReps _ -> do
    let name = identName (binderIdent binder)
        info = case Map.lookup name (csTops st) of
          Just found -> found
          Nothing -> TopInfo "(Ljava/lang/Object;)Ljava/lang/Object;" [VRef] VRef 1
        paramTypes = map (repType . headOrLifted . binderReps) args
        -- Parameters occupy the leading slots: fresh body locals start
        -- after them, or the first local would clobber the first
        -- parameter (observed as tak printing -1 instead of 7).
        stParams = st { csNextSlot = length args
                      , csLocals = Map.fromList
                          [ ((identName (binderIdent param), identOrdinal (binderIdent param)), (slot, vtype))
                          | (slot, (param, vtype)) <- zip [0..] (zip args paramTypes) ]
                      , csClass = clsName }
    stChecked <- checkParams args paramTypes stParams
    (retType, ops, stBody) <- cExpr body stChecked
    let ret = case typeReps of
          Just [rep] -> repType rep
          _ -> retType
    _ <- if ret == retType then Right () else refuse ("result type mismatch in " ++ name)
    let endOp = case ret of
          VInt -> OIReturn
          VRef -> OAReturn
        locals = take (csNextSlot stBody) (methodLocals stBody)
    Right (AsmMethod name (tiDesc info) 0x0009 (csNextSlot stBody) locals (ops ++ [endOp]), st)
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
compileMain clsName entry entryDesc argInts = Right (AsmMethod "main" "([Ljava/lang/String;)V" 0x0009 1 [VRef] ops)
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

-- | Compile an expression to stack code plus its static type.
cExpr :: AstExpr -> CState -> Either String (VType, [Op], CState)
cExpr expr st = case expr of
  AstLit lit -> do
    (vtype, ops) <- cLit lit
    Right (vtype, ops, st)
  AstApp fun [] -> case lookupLocal fun st of
    Right (slot, vtype) ->
      Right (vtype, [case vtype of VInt -> OLoadInt slot; VRef -> OLoadRef slot], st)
    Left _ -> cApp fun [] st
  AstOp (PrimOp name) args reps _ -> cPrimOp name args reps st
  AstOp _ _ _ _ -> refuse "foreign/primcall operations are outside the runnable subset"
  AstApp fun args -> cApp fun args st
  AstCon con args _ -> cCon con args st
  AstCase scrut binder altType alts -> cCase scrut binder altType alts st
  AstLet _ binds body -> cLet binds body st
  AstLetNoEscape _ binds body -> cLet binds body st
  AstTick _ body -> cExpr body st

-- | Compile a literal.
cLit :: AstLiteral -> Either String (VType, [Op])
cLit (NumberLiteral rep text)
  | rep == "int" = case (reads text :: [(Integer, String)]) of
      [(n, "")] -> if n >= -2147483648 && n <= 2147483647
        then Right (VInt, [OConstInt (fromInteger n)])
        else refuse "integer literal out of Int range"
      _ -> refuse ("bad integer literal " ++ text)
cLit _ = refuse "non-Int literals are outside the runnable subset"

-- | Compile a call argument.
cArg :: AstArg -> CState -> Either String (VType, [Op], CState)
cArg (AstVar ident) st = do
  (slot, vtype) <- lookupLocal ident st
  Right (vtype, [case vtype of VInt -> OLoadInt slot; VRef -> OLoadRef slot], st)
cArg (AstLitArg lit) st = do
  (vtype, ops) <- cLit lit
  Right (vtype, ops, st)

-- | Compile a primitive operation application.
cPrimOp :: String -> [AstArg] -> [AstRep] -> CState -> Either String (VType, [Op], CState)
cPrimOp name args reps st = do
  _ <- case reps of
    (rep : _) | repSpelling rep == "int" -> Right ()
    _ -> refuse ("non-Int primop result " ++ name)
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

-- | Compile a comparison to @0\/1@ with fresh labels.
cCompare :: EqKind -> [Op] -> CState -> Either String (VType, [Op], CState)
cCompare kind ops st =
  let (ltrue, st1) = freshLabel "cmpT" st
      (lend, st2) = freshLabel "cmpE" st1
  in Right (VInt, ops ++ [OIfIcmp kind ltrue, OConstInt 0, OGoto lend
    , OLabel ltrue, OConstInt 1, OLabel lend], st2)

-- | Compile call arguments left to right.
cArgs :: [AstArg] -> CState -> Either String ([VType], [Op], CState)
cArgs [] st = Right ([], [], st)
cArgs (arg : args) st = do
  (vtype, ops, st1) <- cArg arg st
  (vtypes, tailOps, st2) <- cArgs args st1
  Right (vtype : vtypes, ops ++ tailOps, st2)

-- | Compile a top-level application.
cApp :: AstIdent -> [AstArg] -> CState -> Either String (VType, [Op], CState)
cApp fun args st = do
  let name = identName fun
  info <- case Map.lookup name (csTops st) of
    Just found -> Right found
    Nothing -> refuse ("call to unknown binding " ++ name)
  if length args /= tiArity info
    then refuse ("arity mismatch calling " ++ name)
    else Right ()
  (types, ops, st1) <- cArgs args st
  _ <- if types == tiParams info
    then Right ()
    else refuse ("argument type mismatch calling " ++ name)
  Right (tiRet info, ops ++ [OInvokeStatic (csClass st) name (tiDesc info)], st1)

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
      (types, ops, st1) <- cArgs args st
      _ <- if types == ciFields info
        then Right ()
        else refuse ("constructor field type mismatch " ++ name)
      let desc = "(" ++ concatMap fieldDesc (ciFields info) ++ ")V"
      Right (VRef, [ONew cls, ODup] ++ ops
        ++ [OInvokeSpecial cls "<init>" desc], st1)

-- | Compile a case expression.
cCase :: AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cCase scrut binder altType alts st = case altType of
  PrimAlt rep
    | repSpelling rep == "int" -> cIntCase scrut binder alts st
    | otherwise -> refuse "non-Int case discriminant"
  AlgAlt _ -> cAlgCase scrut binder alts st
  _ -> refuse "poly/multi case is outside the runnable subset"

-- | Compile an integer case: decision list over literals.
cIntCase :: AstExpr -> AstBinder -> [AstAlt] -> CState -> Either String (VType, [Op], CState)
cIntCase scrut binder alts st = do
  (scrutType, scrutOps, st1) <- cExpr scrut st
  _ <- if scrutType == VInt then Right () else refuse "non-Int integer-case scrutinee"
  (slot, st2) <- allocLocal binder VInt st1
  let (join, st3) = freshLabel "join" st2
  let storeOps = scrutOps ++ [OStoreInt slot]
  (armType, armOps, st4) <- cIntAlts slot join alts st3
  Right (armType, storeOps ++ armOps ++ [OLabel join], st4)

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

-- | Compile a strict let group: every binding is a nullary closure
-- evaluated once into a fresh local.
-- | Compile a strict let group: every binding is a nullary closure or
-- thunk evaluated once into a fresh local.
cLet :: [AstBind] -> AstExpr -> CState -> Either String (VType, [Op], CState)
cLet [] body st = cExpr body st
cLet (AstBind binder rhs : rest) body st = case rhs of
  AstClosure _ _ _ args value _ _ -> do
    if not (null args)
      then refuse ("local function with parameters " ++ identName (binderIdent binder))
      else Right ()
    cLetValue binder value rest body st
  _ -> refuse "non-closure let binding"

-- | Bind one evaluated value to a fresh local.
cLetValue :: AstBinder -> AstExpr -> [AstBind] -> AstExpr -> CState -> Either String (VType, [Op], CState)
cLetValue binder value rest body st = do
  (valType, valOps, st1) <- cExpr value st
  let want = repType (headOrLifted (binderReps binder))
  _ <- if valType == want then Right () else refuse "let binding type mismatch"
  (slot, st2) <- allocLocal binder want st1
  let storeOp = case want of
        VInt -> OStoreInt slot
        VRef -> OStoreRef slot
  (bodyType, bodyOps, st3) <- cLet rest body st2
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
      storeOp = case fieldType of
        VInt -> OStoreInt fieldSlot
        VRef -> OStoreRef fieldSlot
  (st2, tailOps) <- cExtractFields slot info rest st1
  Right (st2, [ODup, OGetField cls fieldName (fieldDesc fieldType), storeOp] ++ tailOps)
