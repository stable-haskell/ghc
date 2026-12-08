-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell JVM 'ClassFile v69' + runnable '.jar' lowerer for
-- managed host-VM FFI (ADR 0032 §2).
--
-- 'ClassFileWriter.hs' only emits @ghcjvm.rts.Code@ subclasses, so the
-- small host-support carriers ('HostRef', 'HaskellConPair',
-- 'HsHandle', 'ConstSupplier', 'HostAsyncFiber') and the kernel mains
-- are emitted here by a dedicated minimal v69 writer following the
-- same contract: @0xCAFEBABE@, major 69, exact @StackMapTable@
-- frames, and deterministic constant-pool interning. Runnable jars are
-- assembled with 'JarWriter.writeJar' (zero host tools,
-- INV-COMP-006).
--
-- Verification discipline (checked live on Temurin and GraalVM):
-- every branch target carries an explicit frame with an empty operand
-- stack; every local slot keeps one type for the whole method and is
-- assigned before the first frame; exception handlers use
-- @same_locals_1_stack_item_frame@.
module MstgToJvmHostFfi
  ( JClass (..)
  , JField (..)
  , JMethodDef (..)
  , LocType (..)
  , JCatch (..)
  , JInstr (..)
  , JCond (..)
  , FrameSpec (..)
  , emitClassFile
  , buildHostSupportClasses
  , buildKernelJar
  , Kernel (..)
  , kernelMainClass
  , hostSupportClassNames
  , hostTypeToJvmDesc
  , hostSigToJvmDesc
  , checkJvmHostImport
  , lowerJvmHostImport
  , checkJvmHostExport
  ) where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (ord)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64)
import HostVmFfiAst
  ( HostExportDecl (hedHsName, hedMethod, hedOwner, hedTarget)
  , HostFfiPolicy (hfpAllowJavaFfi, hfpJavaAllowlist)
  , HostImportDecl (hidHsName, hidMember, hidOwner, hidSig, hidTarget)
  , HostMemberKind (..)
  , HostSig (HostSig)
  , HostTarget (HostJvm)
  , HostType (..)
  )
import HostVmFfiVerifier (forbiddenClosureTokens, matchJavaAllowlist)
import JarWriter (writeJar)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the frame-table
-- offset census below used an insertion sort with a linear @elem@
-- membership scan per offset (O(N^2) on methods with many branch
-- targets). 'sortUnique' is now one 'Set.fromList'/'Set.toAscList'
-- round trip with byte-identical output: ascending unique offsets.
-- See Note [B3 Codegen Atoms Perf].

-- ---------------------------------------------------------------
-- Symbolic assembly model
-- ---------------------------------------------------------------

-- | Branch conditions (single-consumption @if@ and @if_icmp@ forms).
data JCond
  = JEq | JNe | JLt | JGe | JGt | JLe
  | JICmpEq | JICmpNe | JICmpLt | JICmpGe | JICmpGt | JICmpLe
  | JACmpEq | JACmpNe
  | JNull | JNonNull
  deriving (Eq, Show)

-- | Symbolic bytecode instruction. Field\/method references are
-- symbolic @(owner, name, descriptor)@ triples interned by the
-- assembler; branches name labels resolved in a second pass.
data JInstr
  = JR [Word8]
  | JLabel String
  | JGoto String
  | JIf JCond String
  | JLdcString String
  | JLdcInt Int
  | JLdcLong Integer
  | JLdcDouble Double
  | JNew String
  | JCheckCast String
  | JInstanceOf String
  | JGetStatic String String String
  | JPutStatic String String String
  | JGetField String String String
  | JPutField String String String
  | JInvokeStatic String String String
  | JInvokeVirtual String String String
  | JInvokeSpecial String String String
  | JInvokeInterface String String String
  | JIinc Word8 Int
  deriving (Eq, Show)

-- | Stack-map frame for a label: empty-stack continuation or a single
-- stack item of the named class (exception handlers).
data FrameSpec
  = FSame
  | FStack1 String
  deriving (Eq, Show)

-- | One exception-table row: @[start, end)@ guarded, handler label,
-- catch class internal name.
data JCatch = JCatch
  { jcStart :: String
  , jcEnd :: String
  , jcHandler :: String
  , jcType :: String
  } deriving (Eq, Show)

-- | Local slot type for frame descriptions. 'LTLong' occupies two
-- slots; the second must be described as 'LTTop'.
data LocType
  = LT_Top
  | LT_Int
  | LT_Long
  | LT_Ref String
  deriving (Eq, Show)

-- | One method. 'jmLocals' describes every local slot ('max_locals'
-- entries, padded with 'LT_Top'); every slot keeps one type for the
-- whole method and is assigned before the first frame, so the first
-- explicit frame is a @full_frame@ and the rest are @same@ frames.
data JMethodDef = JMethodDef
  { jmAccess :: Word16
  , jmName :: String
  , jmDesc :: String
  , jmMaxStack :: Int
  , jmMaxLocals :: Int
  , jmLocals :: [LocType]
  , jmCode :: [JInstr]
  , jmCatch :: [JCatch]
  , jmFrames :: [(String, FrameSpec)]
  } deriving (Eq, Show)

-- | One field.
data JField = JField
  { jfAccess :: Word16
  , jfName :: String
  , jfDesc :: String
  } deriving (Eq, Show)

-- | One class.
data JClass = JClass
  { jcAccess :: Word16
  , jcName :: String
  , jcSuper :: String
  , jcIfaces :: [String]
  , jcFields :: [JField]
  , jcMethods :: [JMethodDef]
  } deriving (Eq, Show)

-- | Kernel selector.
data Kernel = KJ1 | KJ2 | KJ3 | KJ4
  deriving (Eq, Ord, Show)

-- | Kernel main class internal name.
kernelMainClass :: Kernel -> String
kernelMainClass KJ1 = "ghcjvm/hostffi/K1Main"
kernelMainClass KJ2 = "ghcjvm/hostffi/K2Main"
kernelMainClass KJ3 = "ghcjvm/hostffi/K3Main"
kernelMainClass KJ4 = "ghcjvm/hostffi/K4Main"

-- | Support class internal names (zero side handle table).
hostSupportClassNames :: [String]
hostSupportClassNames =
  [ "ghcjvm/hostffi/HostRef"
  , "ghcjvm/hostffi/HaskellConPair"
  , "ghcjvm/hostffi/HsHandle"
  , "ghcjvm/hostffi/ConstSupplier"
  , "ghcjvm/hostffi/HostAsyncBox"
  , "ghcjvm/hostffi/HostAsyncCallback"
  , "ghcjvm/hostffi/HostAsyncFiber"
  ]

-- ---------------------------------------------------------------
-- Constant pool builder
-- ---------------------------------------------------------------

data CpKey
  = KUtf8 String
  | KClass String
  | KString String
  | KInt Int
  | KLong Integer
  | KDouble Double
  | KField String String String
  | KMethod String String String
  | KIFaceMethod String String String
  | KNameAndType String String
  deriving (Eq, Ord, Show)

data CpState = CpState
  { cpMap :: Map.Map CpKey Word16
  , cpNext :: Word16
  , cpOut :: [(Word16, CpKey)]
  } deriving (Show)

emptyCp :: CpState
emptyCp = CpState Map.empty 1 []

-- | Intern a constant-pool entry, interning its dependencies first.
-- 'Long'\/'Double' consume two slots (JVMS §4.4.5). Indexes never
-- change once assigned.
intern :: CpKey -> CpState -> (Word16, CpState)
intern key st = case Map.lookup key (cpMap st) of
  Just idx -> (idx, st)
  Nothing ->
    let stD = internDeps key st
        idx = cpNext stD
    in (idx, CpState (Map.insert key idx (cpMap stD)) (idx + slotWidth key)
         ((idx, key) : cpOut stD))
  where
    slotWidth (KLong _) = 2
    slotWidth (KDouble _) = 2
    slotWidth _ = 1

internDeps :: CpKey -> CpState -> CpState
internDeps key st = case key of
  KClass name -> snd (intern (KUtf8 name) st)
  KString s -> snd (intern (KUtf8 s) st)
  KField o n d -> internNameType o n d st
  KMethod o n d -> internNameType o n d st
  KIFaceMethod o n d -> internNameType o n d st
  KNameAndType n d ->
    snd (intern (KUtf8 d) (snd (intern (KUtf8 n) st)))
  KUtf8 _ -> st
  KInt _ -> st
  KLong _ -> st
  KDouble _ -> st
  where
    internNameType o n d s =
      let s1 = snd (intern (KClass o) s)
      in snd (intern (KNameAndType n d) s1)

-- | Constant pool entries reference name indexes inline: we materialize
-- entries as (tag, payload) with symbolic resolution at emission.
data CpBlob
  = BUtf8 [Word8]
  | BClass Word16
  | BString Word16
  | BInt Word32
  | BLong Word32 Word32
  | BDouble Word32 Word32
  | BField Word16 Word16
  | BMethod Word16 Word16
  | BIFaceMethod Word16 Word16
  | BNameAndType Word16 Word16
  deriving (Show)

resolveKey :: CpKey -> CpState -> Either String CpBlob
resolveKey key st = case key of
  KUtf8 s -> Right (BUtf8 (encodeModifiedUtf8 s))
  KClass name -> BClass <$> idx (KUtf8 name)
  KString s -> BString <$> idx (KUtf8 s)
  KInt n -> Right (BInt (fromIntegral n))
  KLong n -> Right (BLong (fromIntegral (n `shiftR` 32)) (fromIntegral n))
  KDouble d -> Right (bDouble d)
  KField o n d -> BField <$> idx (KClass o) <*> idx (KNameAndType n d)
  KMethod o n d -> BMethod <$> idx (KClass o) <*> idx (KNameAndType n d)
  KIFaceMethod o n d ->
    BIFaceMethod <$> idx (KClass o) <*> idx (KNameAndType n d)
  KNameAndType n d -> BNameAndType <$> idx (KUtf8 n) <*> idx (KUtf8 d)
  where
    idx k = case Map.lookup k (cpMap st) of
      Just i -> Right i
      Nothing -> Left ("jvm-host-ffi: missing constant pool entry "
        ++ show k)
    bDouble :: Double -> CpBlob
    bDouble v = BDouble hi lo
      where
        w = doubleToWord v
        hi = fromIntegral (w `shiftR` 32)
        lo = fromIntegral w

-- | Bit-exact 'Double' -> 'Word64' (same primitive 'CilDllWriter'
-- uses for float constants).
doubleToWord :: Double -> Word64
doubleToWord = castDoubleToWord64

-- ---------------------------------------------------------------
-- Two-pass assembler
-- ---------------------------------------------------------------

condOpcode :: JCond -> Word8
condOpcode JEq = 0x99
condOpcode JNe = 0x9A
condOpcode JLt = 0x9B
condOpcode JGe = 0x9C
condOpcode JGt = 0x9D
condOpcode JLe = 0x9E
condOpcode JICmpEq = 0x9F
condOpcode JICmpNe = 0xA0
condOpcode JICmpLt = 0xA1
condOpcode JICmpGe = 0xA2
condOpcode JICmpGt = 0xA3
condOpcode JICmpLe = 0xA4
condOpcode JACmpEq = 0xA5
condOpcode JACmpNe = 0xA6
condOpcode JNull = 0xC6
condOpcode JNonNull = 0xC7

-- | First pass: assign offsets, collect label positions and branch
-- targets. All instructions have statically known sizes.
firstPass :: [JInstr] -> Either String (Map.Map String Int, [String], Int)
firstPass instrs = go instrs 0 Map.empty []
  where
    go [] off labels targets = Right (labels, targets, off)
    go (i : rest) off labels targets = case i of
      JLabel name ->
        if Map.member name labels
          then Left ("jvm-host-ffi: duplicate label '" ++ name ++ "'")
          else go rest off (Map.insert name off labels) targets
      JGoto t -> go rest (off + 3) labels (t : targets)
      JIf _ t -> go rest (off + 3) labels (t : targets)
      JR bs -> go rest (off + length bs) labels targets
      JLdcString _ -> go rest (off + 2) labels targets
      JLdcInt n -> go rest (off + instrSizeLdcInt n) labels targets
      JLdcLong n -> go rest (off + instrSizeLdcLong n) labels targets
      JLdcDouble _ -> go rest (off + 3) labels targets
      JNew _ -> go rest (off + 3) labels targets
      JCheckCast _ -> go rest (off + 3) labels targets
      JInstanceOf _ -> go rest (off + 3) labels targets
      JGetStatic _ _ _ -> go rest (off + 3) labels targets
      JPutStatic _ _ _ -> go rest (off + 3) labels targets
      JGetField _ _ _ -> go rest (off + 3) labels targets
      JPutField _ _ _ -> go rest (off + 3) labels targets
      JInvokeStatic _ _ _ -> go rest (off + 3) labels targets
      JInvokeVirtual _ _ _ -> go rest (off + 3) labels targets
      JInvokeSpecial _ _ _ -> go rest (off + 3) labels targets
      JInvokeInterface _ _ _ -> go rest (off + 5) labels targets
      JIinc _ _ -> go rest (off + 3) labels targets

instrSizeLdcInt :: Int -> Int
instrSizeLdcInt n
  | n >= -1 && n <= 5 = 1
  | n >= -128 && n <= 127 = 2
  | n >= -32768 && n <= 32767 = 3
  | otherwise = 3

instrSizeLdcLong :: Integer -> Int
instrSizeLdcLong n
  | n >= 0 && n <= 1 = 1
  | otherwise = 3

-- | Assemble one method body: constant-pool interning plus code bytes.
-- Returns the code bytes and the exception-table rows as offsets.
assembleCode
  :: String
  -> JMethodDef
  -> CpState
  -> Either String ([Word8], [(Int, Int, Int, Word16)], [Word8], CpState)
assembleCode _owner method st0 = do
  (labels, _, codeLen) <- firstPass (jmCode method)
  -- Intern every referenced constant first (deterministic order),
  -- including frame/catch class names no instruction may mention.
  let st0a = internFrameRefs method st0
  st1 <- internCodeRefs (jmCode method) st0a
  let emit instr off = emitInstr st1 labels off instr
  chunks <- mapM (\(i, off) -> emit i off) (withOffsets (jmCode method))
  let code = concat chunks
  if length code /= codeLen
    then Left "jvm-host-ffi: internal code-length mismatch"
    else Right ()
  catches <- mapM (emitCatch st1 labels) (jmCatch method)
  frames <- emitFrames st1 labels method
  Right (code, catches, frames, st1)
  where
    withOffsets :: [JInstr] -> [(JInstr, Int)]
    withOffsets = go 0
      where
        go _ [] = []
        go off (i : rest) = (i, off) : go (off + instrSize i) rest
    instrSize :: JInstr -> Int
    instrSize (JR bs) = length bs
    instrSize (JLabel _) = 0
    instrSize (JGoto _) = 3
    instrSize (JIf _ _) = 3
    instrSize (JLdcString _) = 2
    instrSize (JLdcInt n) = instrSizeLdcInt n
    instrSize (JLdcLong n) = instrSizeLdcLong n
    instrSize (JLdcDouble _) = 3
    instrSize (JNew _) = 3
    instrSize (JCheckCast _) = 3
    instrSize (JInstanceOf _) = 3
    instrSize (JGetStatic _ _ _) = 3
    instrSize (JPutStatic _ _ _) = 3
    instrSize (JGetField _ _ _) = 3
    instrSize (JPutField _ _ _) = 3
    instrSize (JInvokeStatic _ _ _) = 3
    instrSize (JInvokeVirtual _ _ _) = 3
    instrSize (JInvokeSpecial _ _ _) = 3
    instrSize (JInvokeInterface _ _ _) = 5
    instrSize (JIinc _ _) = 3
    emitCatch st lab (JCatch s e h t) = do
      sOff <- at lab s
      eOff <- at lab e
      hOff <- at lab h
      tIdx <- if null t then Right 0 else cpClassIdx st t
      Right (sOff, eOff, hOff, tIdx)
    at lab name = case Map.lookup name lab of
      Just off -> Right off
      Nothing -> Left ("jvm-host-ffi: unresolved label '" ++ name ++ "'")

-- | Total strict left fold replacing every former qualified
-- 'Data.List.foldl'' site in this module (INV-QUAL-004): explicit
-- @[]@ \/ @(:)@ recursion with the accumulator forced at every step,
-- so the result is identical to 'foldl'' on every input with no
-- partial indexing and no lazy left-nest space leak.
foldLeftStrict :: (b -> a -> b) -> b -> [a] -> b
foldLeftStrict _ acc [] = acc
foldLeftStrict f acc (x : xs) =
  let acc' = f acc x
  in acc' `seq` foldLeftStrict f acc' xs

-- | Pre-intern frame/catch class names (locals, handler types,
-- annotated stack items) so frame emission can resolve them.
internFrameRefs :: JMethodDef -> CpState -> CpState
internFrameRefs m st =
  foldLeftStrict (\s c -> snd (intern (KClass c) s)) st classes
  where
    classes = locClasses ++ catchClasses ++ stackClasses
    locClasses = [c | LT_Ref c <- jmLocals m]
    catchClasses = [jcType c | c <- jmCatch m, not (null (jcType c))]
    stackClasses = [c | (_, FStack1 c) <- jmFrames m]

-- | Intern constants referenced by symbolic instructions.
internCodeRefs :: [JInstr] -> CpState -> Either String CpState
internCodeRefs instrs st0 = go instrs st0
  where
    go [] st = Right st
    go (i : rest) st = case i of
      JLdcString s -> go rest (snd (intern (KString s) st))
      JLdcInt n
        | n >= -1 && n <= 5 -> go rest st
        | n >= -128 && n <= 127 -> go rest st
        | n >= -32768 && n <= 32767 -> go rest st
        | otherwise -> go rest (snd (intern (KInt n) st))
      JLdcLong n
        | n == 0 || n == 1 -> go rest st
        | otherwise -> go rest (snd (intern (KLong n) st))
      JLdcDouble d -> go rest (snd (intern (KDouble d) st))
      JNew c -> go rest (snd (intern (KClass c) st))
      JCheckCast c -> go rest (snd (intern (KClass c) st))
      JInstanceOf c -> go rest (snd (intern (KClass c) st))
      JGetStatic o n d -> go rest (snd (intern (KField o n d) st))
      JPutStatic o n d -> go rest (snd (intern (KField o n d) st))
      JGetField o n d -> go rest (snd (intern (KField o n d) st))
      JPutField o n d -> go rest (snd (intern (KField o n d) st))
      JInvokeStatic o n d -> go rest (snd (intern (KMethod o n d) st))
      JInvokeVirtual o n d -> go rest (snd (intern (KMethod o n d) st))
      JInvokeSpecial o n d -> go rest (snd (intern (KMethod o n d) st))
      JInvokeInterface o n d ->
        go rest (snd (intern (KIFaceMethod o n d) st))
      JR _ -> go rest st
      JLabel _ -> go rest st
      JGoto _ -> go rest st
      JIf _ _ -> go rest st
      JIinc _ _ -> go rest st

cpClassIdx :: CpState -> String -> Either String Word16
cpClassIdx st c = case Map.lookup (KClass c) (cpMap st) of
  Just i -> Right i
  Nothing -> Left ("jvm-host-ffi: missing class entry " ++ c)

-- | Emit one instruction at the given offset.
emitInstr
  :: CpState -> Map.Map String Int -> Int -> JInstr -> Either String [Word8]
emitInstr st labels off instr = case instr of
  JR bs -> Right bs
  JLabel _ -> Right []
  JGoto t -> do
    target <- need t
    Right (emitBranch 0xA7 off target)
  JIf cond t -> do
    target <- need t
    Right (emitBranch (condOpcode cond) off target)
  JLdcString s -> case Map.lookup (KString s) (cpMap st) of
    Just idx
      | idx <= 0xFF -> Right [0x12, fromIntegral idx]
      | otherwise ->
          Left "jvm-host-ffi: string constant pool index too large"
    Nothing -> Left "jvm-host-ffi: missing string constant"
  JLdcInt n
    | n >= -1 && n <= 5 -> Right [fromIntegral (0x02 + n + 1)]
    | n >= -128 && n <= 127 ->
        Right [0x10, fromIntegral (n .&. 0xFF)]
    | n >= -32768 && n <= 32767 ->
        Right [0x11, byteAt n 8, byteAt n 0]
    -- Always ldc_w: firstPass sizes this fallback as 3 bytes and
    -- the pool index is not known until after that pass.
    | otherwise -> case Map.lookup (KInt n) (cpMap st) of
        Just idx -> emitLdcW idx
        Nothing -> Left "jvm-host-ffi: missing int constant"
  JLdcLong n
    | n == 0 -> Right [0x09]
    | n == 1 -> Right [0x0A]
    | otherwise -> case Map.lookup (KLong n) (cpMap st) of
        Just idx -> emitLdc2W idx
        Nothing -> Left "jvm-host-ffi: missing long constant"
  JLdcDouble _ -> case Map.lookup (KDouble 0) (cpMap st) of
    _ -> Left "jvm-host-ffi: double constants unsupported"
  JNew c -> field2 0xBB (KClass c)
  JCheckCast c -> field2 0xC0 (KClass c)
  JInstanceOf c -> field2 0xC1 (KClass c)
  JGetStatic o n d -> field2 0xB2 (KField o n d)
  JPutStatic o n d -> field2 0xB3 (KField o n d)
  JGetField o n d -> field2 0xB4 (KField o n d)
  JPutField o n d -> field2 0xB5 (KField o n d)
  JInvokeStatic o n d -> field2 0xB8 (KMethod o n d)
  JInvokeVirtual o n d -> field2 0xB6 (KMethod o n d)
  JInvokeSpecial o n d -> field2 0xB7 (KMethod o n d)
  JInvokeInterface o n d -> do
    idx <- needKey (KIFaceMethod o n d)
    slots <- countInterfaceSlots d
    Right [0xB9, hi idx, lo idx, fromIntegral slots, 0x00]
  JIinc slot c
    | slot <= 0xFF && c >= -128 && c <= 127 ->
        Right [0x84, slot, fromIntegral (c .&. 0xFF)]
    | otherwise -> Left "jvm-host-ffi: iinc out of range"
  where
    need t = case Map.lookup t labels of
      Just o -> Right o
      Nothing -> Left ("jvm-host-ffi: unresolved label '" ++ t ++ "'")
    needKey k = case Map.lookup k (cpMap st) of
      Just i -> Right i
      Nothing -> Left "jvm-host-ffi: missing constant pool entry"
    field2 op k = do
      idx <- needKey k
      if idx == 0
        then Left "jvm-host-ffi: bad constant pool index 0"
        else Right [op, hi idx, lo idx]
    emitLdcW idx = Right [0x13, hi idx, lo idx]
    emitLdc2W idx = Right [0x14, hi idx, lo idx]
    hi idx = fromIntegral (idx `shiftR` 8)
    lo idx = fromIntegral (idx .&. 0xFF)

-- | Branch with a signed 16-bit PC-relative offset (from the opcode).
emitBranch :: Word8 -> Int -> Int -> [Word8]
emitBranch op off target =
  let delta = target - off
  in [op, byteAt delta 8, byteAt delta 0]

byteAt :: Int -> Int -> Word8
byteAt v s = fromIntegral ((v `shiftR` s) .&. 0xFF)

-- | Count stack slots consumed by an interface call site (object +
-- args, longs\/doubles double-wide) for the 'invokeinterface' count
-- byte, derived from the method descriptor.
countInterfaceSlots :: String -> Either String Int
countInterfaceSlots desc = do
  (params, _) <- splitDescriptor desc
  Right (1 + sum (map slotWidth params))
  where
    slotWidth "J" = 2
    slotWidth "D" = 2
    slotWidth _ = 1

splitDescriptor :: String -> Either String ([String], String)
splitDescriptor s = case s of
  ('(' : rest) -> case break (== ')') rest of
    (params, ')' : ret) -> do
      ps <- splitTypes params
      Right (ps, ret)
    _ -> Left ("jvm-host-ffi: bad descriptor '" ++ s ++ "'")
  _ -> Left ("jvm-host-ffi: bad descriptor '" ++ s ++ "'")

splitTypes :: String -> Either String [String]
splitTypes "" = Right []
splitTypes s@(c : _) = case c of
  'B' -> cons "B" 1
  'C' -> cons "C" 1
  'D' -> cons "D" 1
  'F' -> cons "F" 1
  'I' -> cons "I" 1
  'J' -> cons "J" 1
  'S' -> cons "S" 1
  'Z' -> cons "Z" 1
  'V' -> cons "V" 1
  'L' -> case break (== ';') (drop 1 s) of
    (cls, ';' : after) -> ((("L" ++ cls ++ ";") :) <$> splitTypes after)
    _ -> Left ("jvm-host-ffi: bad descriptor '" ++ s ++ "'")
  '[' -> do
    rest <- splitTypes (drop 1 s)
    case rest of
      [] -> Left ("jvm-host-ffi: bad array descriptor '" ++ s ++ "'")
      (t : ts) -> Right (("[" ++ t) : ts)
  _ -> Left ("jvm-host-ffi: bad descriptor '" ++ s ++ "'")
  where
    cons t n = ((t :) <$> splitTypes (drop n s))

-- ---------------------------------------------------------------
-- StackMapTable emission
-- ---------------------------------------------------------------

-- | Emit @StackMapTable@ frames for branch targets and handlers in
-- ascending offset order. Empty when the method has no branches.
emitFrames
  :: CpState
  -> Map.Map String Int
  -> JMethodDef
  -> Either String [Word8]
emitFrames st labels method = do
  handlerOffs <- mapM handlerOff (jmCatch method)
  let branchTargets =
        [off | t <- referencedLabels, Just off <- [Map.lookup t labels]]
      referencedLabels =
        [t | JGoto t <- instrs] ++ [t | JIf _ t <- instrs]
      instrs = jmCode method
      needed = sortUnique (branchTargets ++ handlerOffs)
  case needed of
    [] -> Right []
    ordered -> do
      frames <- go ordered (-1) True
      Right (u16be (length ordered) ++ concat frames)
  where
    handlerOff (JCatch _ _ h _) = case Map.lookup h labels of
      Just off -> Right off
      Nothing -> Left ("jvm-host-ffi: unresolved handler '" ++ h ++ "'")
    -- See Note [B3 Codegen Atoms Perf].
    sortUnique = Set.toAscList . Set.fromList
    stackOf off = case [tp | JCatch _ _ h tp <- jmCatch method
                           , Map.lookup h labels == Just off] of
      (tp : _) -> FStack1 tp
      [] -> case [spec | (name, spec) <- jmFrames method
                       , Map.lookup name labels == Just off] of
        (spec : _) -> spec
        [] -> FSame
    go [] _ _ = Right []
    go (off : rest) prev isFirst = do
      f <- emitOne off prev isFirst (stackOf off)
      fs <- go rest off False
      Right (f : fs)
    -- The first explicit frame is a @full_frame@: locals were assigned
    -- on the straight-line preamble and differ from method entry.
    emitOne off prev isFirst spec = do
      let delta = off - prev - 1
      if delta < 0 || delta > 0xFFFF
        then Left "jvm-host-ffi: bad frame offset"
        else if isFirst then emitFull delta spec else emitSame delta spec
    emitFull delta spec = do
      localBytes <- mapM encodeLocal frameEntries
      stackBytes <- case spec of
        FSame -> Right []
        FStack1 cls -> do
          cidx <- cpClassIdx st cls
          let ci = fromIntegral cidx :: Int
          Right [7, hiW ci, loW ci]
      Right ([255, hiW delta, loW delta]
        ++ u16be (length frameEntries) ++ concat localBytes
        ++ u16be (case spec of FSame -> 0; FStack1 _ -> 1)
        ++ stackBytes)
    emitSame delta spec = case spec of
      FSame
        | delta < 64 -> Right [fromIntegral delta]
        | otherwise -> Right [251, hiW delta, loW delta]
      FStack1 cls -> do
        cidx <- cpClassIdx st cls
        let ci = fromIntegral cidx :: Int
        if delta < 64
          then Right [fromIntegral (64 + delta), 7, hiW ci, loW ci]
          else Right [247, hiW delta, loW delta, 7, hiW ci, loW ci]
    paddedLocals =
      take (jmMaxLocals method) (jmLocals method ++ repeat LT_Top)
    -- JVMS §4.7.4: a 'long' (or 'double') occupies two local variable
    -- slots ('max_locals') but contributes a single
    -- 'verification_type_info' entry: no 'Top_variable_info' follows
    -- 'Long_variable_info' in the frame's locals array.
    frameEntries = collapseWide paddedLocals
    collapseWide [] = []
    collapseWide (LT_Long : LT_Top : rest) = LT_Long : collapseWide rest
    collapseWide (x : rest) = x : collapseWide rest
    encodeLocal LT_Top = Right [0]
    encodeLocal LT_Int = Right [1]
    encodeLocal LT_Long = Right [4]
    encodeLocal (LT_Ref cls) = do
      cidx <- cpClassIdx st cls
      let ci = fromIntegral cidx :: Int
      Right [7, hiW ci, loW ci]
    hiW, loW :: Int -> Word8
    hiW v = fromIntegral ((v `shiftR` 8) .&. 0xFF)
    loW v = fromIntegral (v .&. 0xFF)

u16be :: Int -> [Word8]
u16be v = [fromIntegral ((v `shiftR` 8) .&. 0xFF), fromIntegral (v .&. 0xFF)]

u16w :: Word16 -> [Word8]
u16w v = [fromIntegral (v `shiftR` 8), fromIntegral (v .&. 0xFF)]

u32be :: Word32 -> [Word8]
u32be v = [ fromIntegral ((v `shiftR` 24) .&. 0xFF)
          , fromIntegral ((v `shiftR` 16) .&. 0xFF)
          , fromIntegral ((v `shiftR` 8) .&. 0xFF)
          , fromIntegral (v .&. 0xFF)
          ]

-- | Java modified UTF-8 (null as 0xC0 0x80, no 4-byte forms: the
-- kernels only need ASCII plus '|'\/':' which are ASCII).
encodeModifiedUtf8 :: String -> [Word8]
encodeModifiedUtf8 = concatMap enc
  where
    enc c =
      let o = ord c
      in if o == 0 then [0xC0, 0x80]
        else if o < 0x80 then [fromIntegral o]
        else if o < 0x800
          then [ fromIntegral (0xC0 .|. (o `shiftR` 6))
               , fromIntegral (0x80 .|. (o .&. 0x3F))
               ]
          else [ fromIntegral (0xE0 .|. (o `shiftR` 12))
               , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
               , fromIntegral (0x80 .|. (o .&. 0x3F))
               ]

-- ---------------------------------------------------------------
-- Class file emission
-- ---------------------------------------------------------------

-- | Emit one @ClassFile v69@ image: magic, version 69.0, interned
-- constant pool, fields, methods with @Code@ (plus @StackMapTable@
-- exactly when the method branches or catches).
emitClassFile :: JClass -> Either String ByteString
emitClassFile cls = do
  (st, fieldBlobs, methodBlobs) <- buildMembers cls
  poolBytes <- emitPool st
  thisIdx <- needIdx st (KClass (jcName cls))
  superIdx <- needIdx st (KClass (jcSuper cls))
  ifaceIdxs <- mapM (needIdx st . KClass) (jcIfaces cls)
  let hdr = [0xCA, 0xFE, 0xBA, 0xBE]
        ++ u16be 0 ++ u16be 69
        ++ u16be (fromIntegral (cpNext st))
      body = poolBytes
        ++ u16be (fromIntegral (jcAccess cls))
        ++ u16w thisIdx ++ u16w superIdx
        ++ u16be (length ifaceIdxs) ++ concatMap u16w ifaceIdxs
        ++ u16be (length fieldBlobs) ++ concat fieldBlobs
        ++ u16be (length methodBlobs) ++ concat methodBlobs
        ++ u16be 0
  Right (BS.pack (hdr ++ body))
  where
    needIdx st k = case Map.lookup k (cpMap st) of
      Just i -> Right i
      Nothing -> Left "jvm-host-ffi: missing class constant"

-- | Intern structural names, assemble every method body (growing the
-- pool deterministically), then freeze the pool. Interning never
-- renumbers, so pre-interned indexes stay valid throughout.
buildMembers :: JClass -> Either String (CpState, [[Word8]], [[Word8]])
buildMembers cls = do
  let st4 = foldLeftStrict internFieldName preSt (jcFields cls)
      st5 = foldLeftStrict internMethodName st4 (jcMethods cls)
  fieldBlobs <- emitFields st5 (jcFields cls)
  (stFinal, methodBlobs) <- emitMethods (jcName cls) st5 (jcMethods cls)
  Right (stFinal, fieldBlobs, methodBlobs)
  where
    preSt =
      let st0 = emptyCp
          st1 = snd (intern (KClass (jcName cls)) st0)
          st2 = snd (intern (KClass (jcSuper cls)) st1)
          st3 = foldLeftStrict (\st i -> snd (intern (KClass i) st)) st2
            (jcIfaces cls)
          st3a = snd (intern (KUtf8 "Code") st3)
      in snd (intern (KUtf8 "StackMapTable") st3a)
    internFieldName st f =
      snd (intern (KUtf8 (jfName f)) (snd (intern (KUtf8 (jfDesc f)) st)))
    internMethodName st m =
      snd (intern (KUtf8 (jmName m)) (snd (intern (KUtf8 (jmDesc m)) st)))

emitFields :: CpState -> [JField] -> Either String [[Word8]]
emitFields st = mapM emitOne
  where
    emitOne f = do
      nameIdx <- needIdx st (KUtf8 (jfName f))
      descIdx <- needIdx st (KUtf8 (jfDesc f))
      Right (u16be (fromIntegral (jfAccess f)) ++ u16w nameIdx
        ++ u16w descIdx ++ u16be 0)
    needIdx s k = case Map.lookup k (cpMap s) of
      Just i -> Right i
      Nothing -> Left "jvm-host-ffi: missing field constant"

emitMethods
  :: String -> CpState -> [JMethodDef] -> Either String (CpState, [[Word8]])
emitMethods _ st [] = Right (st, [])
emitMethods owner st (m : rest) = do
  nameIdx <- needIdx st (KUtf8 (jmName m))
  descIdx <- needIdx st (KUtf8 (jmDesc m))
  (code, catches, frames, st1) <- assembleCode owner m st
  codeAttr <- buildCodeAttr st1 m code catches frames
  (st2, blobs) <- emitMethods owner st1 rest
  let blob = u16be (fromIntegral (jmAccess m)) ++ u16w nameIdx
        ++ u16w descIdx ++ u16be 1 ++ codeAttr
  Right (st2, blob : blobs)
  where
    needIdx s k = case Map.lookup k (cpMap s) of
      Just i -> Right i
      Nothing -> Left "jvm-host-ffi: missing method constant"

-- | Build the @Code@ attribute with an optional @StackMapTable@.
buildCodeAttr
  :: CpState
  -> JMethodDef
  -> [Word8]
  -> [(Int, Int, Int, Word16)]
  -> [Word8]
  -> Either String [Word8]
buildCodeAttr st m code catches frames = do
  codeIdx <- needAttr "Code"
  smtIdx <- needAttr "StackMapTable"
  let codeLen = length code
  if codeLen > 0xFFFF
    then Left "jvm-host-ffi: method code too large"
    else Right ()
  let catchBytes = concatMap catchRow catches
      attrBody = u16be (jmMaxStack m) ++ u16be (jmMaxLocals m)
        ++ u32be (fromIntegral codeLen) ++ code
        ++ u16be (length catches) ++ catchBytes
        ++ u16be (if null frames then 0 else 1)
        ++ (if null frames then []
            else u16w smtIdx ++ u32be (fromIntegral (length frames))
              ++ frames)
  Right (u16w codeIdx ++ u32be (fromIntegral (length attrBody)) ++ attrBody)
  where
    needAttr name = case Map.lookup (KUtf8 name) (cpMap st) of
      Just i -> Right i
      Nothing -> Left ("jvm-host-ffi: missing attribute " ++ name)
    catchRow (s, e, h, t) =
      u16be s ++ u16be e ++ u16be h ++ u16w t

-- | Emit the constant pool in index order. Long\/Double consume two
-- slots (the second is unusable padding, per JVMS §4.4.5).
emitPool :: CpState -> Either String [Word8]
emitPool st = do
  let ordered = reverse (cpOut st)
  blobs <- mapM (\(idx, key) -> resolveKey key st >>= emitBlob idx) ordered
  Right (concat blobs)
  where
    emitBlob _ blob = case blob of
      BUtf8 bs -> Right ([0x01] ++ u16be (length bs) ++ bs)
      BClass n -> Right ([0x07] ++ u16be (fromIntegral n))
      BString n -> Right ([0x08] ++ u16be (fromIntegral n))
      BInt v -> Right ([0x03] ++ u32be v)
      BLong hi lo -> Right ([0x05] ++ u32be hi ++ u32be lo)
      BDouble hi lo -> Right ([0x06] ++ u32be hi ++ u32be lo)
      BField c n -> Right ([0x09] ++ u16be (fromIntegral c)
        ++ u16be (fromIntegral n))
      BMethod c n -> Right ([0x0A] ++ u16be (fromIntegral c)
        ++ u16be (fromIntegral n))
      BIFaceMethod c n -> Right ([0x0B] ++ u16be (fromIntegral c)
        ++ u16be (fromIntegral n))
      BNameAndType n d -> Right ([0x0C] ++ u16be (fromIntegral n)
        ++ u16be (fromIntegral d))

-- ---------------------------------------------------------------
-- Support classes
-- ---------------------------------------------------------------

mkMethod :: Word16 -> String -> String -> Int -> Int -> [LocType]
         -> [JInstr] -> JMethodDef
mkMethod acc name desc ms ml locals code =
  JMethodDef acc name desc ms ml locals code [] []

mkBranchMethod :: Word16 -> String -> String -> Int -> Int -> [LocType]
               -> [JInstr] -> [JCatch] -> [(String, FrameSpec)] -> JMethodDef
mkBranchMethod acc name desc ms ml locals code catches frames =
  JMethodDef acc name desc ms ml locals code catches frames

hostRefClass :: JClass
hostRefClass = JClass 0x0031 "ghcjvm/hostffi/HostRef" "java/lang/Object" []
  [ JField 0x0011 "target" "Ljava/lang/Object;" ]
  [ mkMethod 0x0001 "<init>" "(Ljava/lang/Object;)V" 2 2
      [LT_Ref "ghcjvm/hostffi/HostRef", LT_Ref "java/lang/Object"]
      [ JR [0x2A]
      , JInvokeSpecial "java/lang/Object" "<init>" "()V"
      , JR [0x2A, 0x2B]
      , JPutField "ghcjvm/hostffi/HostRef" "target" "Ljava/lang/Object;"
      , JR [0xB1]
      ]
  , mkMethod 0x0009 "isSemanticHaskellRoot" "()Z" 1 0 []
      [ JR [0x03, 0xAC] ]
  ]

conPairClass :: JClass
conPairClass = JClass 0x0031 "ghcjvm/hostffi/HaskellConPair"
  "java/lang/Object" []
  [ JField 0x0011 "r0" "Ljava/lang/Object;"
  , JField 0x0011 "r1" "Ljava/lang/Object;"
  ]
  [ mkMethod 0x0001 "<init>" "(Ljava/lang/Object;Ljava/lang/Object;)V" 3 3
      [ LT_Ref "ghcjvm/hostffi/HaskellConPair"
      , LT_Ref "java/lang/Object"
      , LT_Ref "java/lang/Object"
      ]
      [ JR [0x2A]
      , JInvokeSpecial "java/lang/Object" "<init>" "()V"
      , JR [0x2A, 0x2B]
      , JPutField "ghcjvm/hostffi/HaskellConPair" "r0" "Ljava/lang/Object;"
      , JR [0x2A, 0x2C]
      , JPutField "ghcjvm/hostffi/HaskellConPair" "r1" "Ljava/lang/Object;"
      , JR [0xB1]
      ]
  , mkMethod 0x0009 "of"
      "(Ljava/lang/Object;Ljava/lang/Object;)Lghcjvm/hostffi/HaskellConPair;"
      4 2
      [LT_Ref "java/lang/Object", LT_Ref "java/lang/Object"]
      [ JNew "ghcjvm/hostffi/HaskellConPair"
      , JR [0x59, 0x2A, 0x2B]
      , JInvokeSpecial "ghcjvm/hostffi/HaskellConPair" "<init>"
          "(Ljava/lang/Object;Ljava/lang/Object;)V"
      , JR [0xB0]
      ]
  ]

hsHandleClass :: JClass
hsHandleClass = JClass 0x0031 "ghcjvm/hostffi/HsHandle"
  "java/lang/Object" ["java/lang/AutoCloseable"]
  [ JField 0x0012 "rootId" "J"
  , JField 0x0002 "disposed" "Z"
  , JField 0x000A "roots" "Ljava/util/concurrent/ConcurrentHashMap;"
  , JField 0x000A "nextId" "Ljava/util/concurrent/atomic/AtomicLong;"
  , JField 0x000A "fiberDepth" "I"
  ]
  [ mkMethod 0x0001 "<init>" "(J)V" 3 3
      [LT_Ref "ghcjvm/hostffi/HsHandle", LT_Long, LT_Top]
      [ JR [0x2A]
      , JInvokeSpecial "java/lang/Object" "<init>" "()V"
      , JR [0x2A]
      , JR [0x1F]
      , JPutField "ghcjvm/hostffi/HsHandle" "rootId" "J"
      , JR [0x2A, 0x03]
      , JPutField "ghcjvm/hostffi/HsHandle" "disposed" "Z"
      , JR [0xB1]
      ]
  , mkBranchMethod 0x000A "rootsRef"
      "()Ljava/util/concurrent/ConcurrentHashMap;" 2 0 []
      [ JGetStatic "ghcjvm/hostffi/HsHandle" "roots"
          "Ljava/util/concurrent/ConcurrentHashMap;"
      , JR [0x59]
      , JIf JNonNull "RDONE"
      , JR [0x57]
      , JNew "java/util/concurrent/ConcurrentHashMap"
      , JR [0x59]
      , JInvokeSpecial "java/util/concurrent/ConcurrentHashMap" "<init>" "()V"
      , JR [0x59]
      , JPutStatic "ghcjvm/hostffi/HsHandle" "roots"
          "Ljava/util/concurrent/ConcurrentHashMap;"
      , JLabel "RDONE"
      , JR [0xB0]
      ]
      [] [("RDONE", FStack1 "java/util/concurrent/ConcurrentHashMap")]
  , mkBranchMethod 0x000A "nextIdRef"
      "()Ljava/util/concurrent/atomic/AtomicLong;" 2 0 []
      [ JGetStatic "ghcjvm/hostffi/HsHandle" "nextId"
          "Ljava/util/concurrent/atomic/AtomicLong;"
      , JR [0x59]
      , JIf JNonNull "NDONE"
      , JR [0x57]
      , JNew "java/util/concurrent/atomic/AtomicLong"
      , JR [0x59]
      , JInvokeSpecial "java/util/concurrent/atomic/AtomicLong" "<init>" "()V"
      , JR [0x59]
      , JPutStatic "ghcjvm/hostffi/HsHandle" "nextId"
          "Ljava/util/concurrent/atomic/AtomicLong;"
      , JLabel "NDONE"
      , JR [0xB0]
      ]
      [] [("NDONE", FStack1 "java/util/concurrent/atomic/AtomicLong")]
  , mkMethod 0x0009 "exportTriplePlus7" "()Lghcjvm/hostffi/HsHandle;" 6 3
      [LT_Long, LT_Top, LT_Ref "ghcjvm/hostffi/HsHandle"]
      [ JInvokeStatic "ghcjvm/hostffi/HsHandle" "nextIdRef"
          "()Ljava/util/concurrent/atomic/AtomicLong;"
      , JInvokeVirtual "java/util/concurrent/atomic/AtomicLong"
          "incrementAndGet" "()J"
      , JR [0x3F]
      , JNew "ghcjvm/hostffi/HsHandle"
      , JR [0x59, 0x1E]
      , JInvokeSpecial "ghcjvm/hostffi/HsHandle" "<init>" "(J)V"
      , JR [0x3A, 0x02]
      , JInvokeStatic "ghcjvm/hostffi/HsHandle" "rootsRef"
          "()Ljava/util/concurrent/ConcurrentHashMap;"
      , JR [0x1E]
      , JInvokeStatic "java/lang/Long" "valueOf" "(J)Ljava/lang/Long;"
      , JLdcString "triple-plus-7"
      , JInvokeVirtual "java/util/concurrent/ConcurrentHashMap" "put"
          "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"
      , JR [0x57, 0x2C, 0xB0]
      ]
  , mkBranchMethod 0x0001 "invokeLong" "(J)J" 6 5
      [ LT_Ref "ghcjvm/hostffi/HsHandle", LT_Long, LT_Top, LT_Long, LT_Top ]
      -- Every declared local is assigned before the first frame: the
      -- scratch long is zero-initialised up front (JVMS: a frame may
      -- not claim 'long' for a slot that is still 'top' on entry).
      [ JR [0x09, 0x42]
      , JR [0x2A]
      , JGetField "ghcjvm/hostffi/HsHandle" "disposed" "Z"
      , JIf JEq "ILIVE"
      , JNew "java/lang/IllegalStateException"
      , JR [0x59]
      , JLdcString "HsHandle already closed"
      , JInvokeSpecial "java/lang/IllegalStateException" "<init>"
          "(Ljava/lang/String;)V"
      , JR [0xBF]
      , JLabel "ILIVE"
      , JGetStatic "ghcjvm/hostffi/HsHandle" "fiberDepth" "I"
      , JR [0x04, 0x60]
      , JPutStatic "ghcjvm/hostffi/HsHandle" "fiberDepth" "I"
      , JR [0x1F]
      , JLdcLong 3
      , JR [0x69]
      , JLdcLong 7
      , JR [0x61, 0x42]
      , JGetStatic "ghcjvm/hostffi/HsHandle" "fiberDepth" "I"
      , JR [0x04, 0x64]
      , JPutStatic "ghcjvm/hostffi/HsHandle" "fiberDepth" "I"
      , JR [0x21, 0xAD]
      ]
      [] []
  , mkBranchMethod 0x0001 "invokeString"
      "(Ljava/lang/String;)Ljava/lang/String;" 3 2
      [ LT_Ref "ghcjvm/hostffi/HsHandle", LT_Ref "java/lang/String" ]
      [ JR [0x2A]
      , JGetField "ghcjvm/hostffi/HsHandle" "disposed" "Z"
      , JIf JEq "SLIVE"
      , JNew "java/lang/IllegalStateException"
      , JR [0x59]
      , JLdcString "HsHandle already closed"
      , JInvokeSpecial "java/lang/IllegalStateException" "<init>"
          "(Ljava/lang/String;)V"
      , JR [0xBF]
      , JLabel "SLIVE"
      , JNew "java/lang/StringBuilder"
      , JR [0x59, 0x2B]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>"
          "(Ljava/lang/String;)V"
      , JLdcString "!"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JR [0xB0]
      ]
      [] []
  , mkBranchMethod 0x0001 "close" "()V" 6 2
      [ LT_Ref "ghcjvm/hostffi/HsHandle"
      , LT_Ref "java/util/concurrent/ConcurrentHashMap"
      ]
      [ JInvokeStatic "ghcjvm/hostffi/HsHandle" "rootsRef"
          "()Ljava/util/concurrent/ConcurrentHashMap;"
      , JR [0x3A, 0x01, 0x2B]
      , JIf JNull "CNULL"
      , JR [0x2B, 0x2A]
      , JGetField "ghcjvm/hostffi/HsHandle" "rootId" "J"
      , JInvokeStatic "java/lang/Long" "valueOf" "(J)Ljava/lang/Long;"
      , JInvokeVirtual "java/util/concurrent/ConcurrentHashMap" "remove"
          "(Ljava/lang/Object;)Ljava/lang/Object;"
      , JR [0x57]
      , JGoto "CDONE"
      , JLabel "CNULL"
      , JR [0x2B, 0x57]
      , JLabel "CDONE"
      , JR [0x2A, 0x04]
      , JPutField "ghcjvm/hostffi/HsHandle" "disposed" "Z"
      , JR [0xB1]
      ]
      [] []
  ]

constSupplierClass :: JClass
constSupplierClass = JClass 0x0031 "ghcjvm/hostffi/ConstSupplier"
  "java/lang/Object" ["java/util/function/Supplier"]
  [ JField 0x0002 "v" "J" ]
  [ mkMethod 0x0001 "<init>" "(J)V" 3 3
      [LT_Ref "ghcjvm/hostffi/ConstSupplier", LT_Long, LT_Top]
      [ JR [0x2A]
      , JInvokeSpecial "java/lang/Object" "<init>" "()V"
      , JR [0x2A, 0x1F]
      , JPutField "ghcjvm/hostffi/ConstSupplier" "v" "J"
      , JR [0xB1]
      ]
  , mkMethod 0x0001 "get" "()Ljava/lang/Object;" 2 1
      [LT_Ref "ghcjvm/hostffi/ConstSupplier"]
      [ JR [0x2A]
      , JGetField "ghcjvm/hostffi/ConstSupplier" "v" "J"
      , JInvokeStatic "java/lang/Long" "valueOf" "(J)Ljava/lang/Long;"
      , JR [0xB0]
      ]
  ]

-- | Async result box: the @whenComplete@ callback publishes either
-- the value or the failure here and releases the latch. Volatile
-- fields (no locks, no spinning): the awaiting fiber parks on the
-- latch with zero carrier threads consumed while pending.
hostAsyncBoxClass :: JClass
hostAsyncBoxClass = JClass 0x0031 "ghcjvm/hostffi/HostAsyncBox"
  "java/lang/Object" []
  [ JField 0x0041 "v" "Ljava/lang/Object;"
  , JField 0x0041 "e" "Ljava/lang/Throwable;"
  ]
  [ mkMethod 0x0001 "<init>" "()V" 1 1
      [LT_Ref "ghcjvm/hostffi/HostAsyncBox"]
      [ JR [0x2A]
      , JInvokeSpecial "java/lang/Object" "<init>" "()V"
      , JR [0xB1]
      ]
  ]

-- | @BiConsumer@ callback attached via @CompletableFuture.whenComplete@:
-- stores the outcome in the box and counts the latch down, waking the
-- parked fiber. A failure resumes as a structured @Throwable@ in the
-- box (rethrown by @awaitLong@\/@sumLongs@), never a dropped signal.
hostAsyncCallbackClass :: JClass
hostAsyncCallbackClass =
  JClass 0x0031 "ghcjvm/hostffi/HostAsyncCallback"
    "java/lang/Object" ["java/util/function/BiConsumer"]
  [ JField 0x0012 "box" "Lghcjvm/hostffi/HostAsyncBox;"
  , JField 0x0012 "latch" "Ljava/util/concurrent/CountDownLatch;"
  ]
  [ mkMethod 0x0001 "<init>"
      "(Lghcjvm/hostffi/HostAsyncBox;Ljava/util/concurrent/CountDownLatch;)V"
      3 3
      [ LT_Ref "ghcjvm/hostffi/HostAsyncCallback"
      , LT_Ref "ghcjvm/hostffi/HostAsyncBox"
      , LT_Ref "java/util/concurrent/CountDownLatch"
      ]
      [ JR [0x2A]
      , JInvokeSpecial "java/lang/Object" "<init>" "()V"
      , JR [0x2A, 0x2B]
      , JPutField "ghcjvm/hostffi/HostAsyncCallback" "box"
          "Lghcjvm/hostffi/HostAsyncBox;"
      , JR [0x2A, 0x2C]
      , JPutField "ghcjvm/hostffi/HostAsyncCallback" "latch"
          "Ljava/util/concurrent/CountDownLatch;"
      , JR [0xB1]
      ]
  -- Erasure note: @BiConsumer.accept@ is @(Object,Object)V@; the
  -- @Throwable@ leg is recovered with @checkcast@ so the callback
  -- actually overrides the interface method (a @(Object,Throwable)V@
  -- spelling leaves the interface method unimplemented and the
  -- @CountDownLatch@ is never released).
  , mkBranchMethod 0x0001 "accept"
      "(Ljava/lang/Object;Ljava/lang/Object;)V" 2 3
      [ LT_Ref "ghcjvm/hostffi/HostAsyncCallback"
      , LT_Ref "java/lang/Object"
      , LT_Ref "java/lang/Object"
      ]
      [ JR [0x2C]
      , JIf JNonNull "EPATH"
      , JR [0x2A]
      , JGetField "ghcjvm/hostffi/HostAsyncCallback" "box"
          "Lghcjvm/hostffi/HostAsyncBox;"
      , JR [0x2B]
      , JPutField "ghcjvm/hostffi/HostAsyncBox" "v" "Ljava/lang/Object;"
      , JGoto "DONE"
      , JLabel "EPATH"
      , JR [0x2A]
      , JGetField "ghcjvm/hostffi/HostAsyncCallback" "box"
          "Lghcjvm/hostffi/HostAsyncBox;"
      , JR [0x2C]
      , JCheckCast "java/lang/Throwable"
      , JPutField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JLabel "DONE"
      , JR [0x2A]
      , JGetField "ghcjvm/hostffi/HostAsyncCallback" "latch"
          "Ljava/util/concurrent/CountDownLatch;"
      , JInvokeVirtual "java/util/concurrent/CountDownLatch" "countDown" "()V"
      , JR [0xB1]
      ]
      [] []
  ]

hostAsyncFiberClass :: JClass
hostAsyncFiberClass = JClass 0x0031 "ghcjvm/hostffi/HostAsyncFiber"
  "java/lang/Object" [] []
  [ mkBranchMethod 0x0009 "awaitLong"
      "(Ljava/util/concurrent/CompletableFuture;)J" 4 4
      [ LT_Ref "java/util/concurrent/CompletableFuture"
      , LT_Ref "ghcjvm/hostffi/HostAsyncBox"
      , LT_Ref "java/util/concurrent/CountDownLatch"
      , LT_Ref "ghcjvm/hostffi/HostAsyncCallback"
      ]
      [ JNew "ghcjvm/hostffi/HostAsyncBox"
      , JR [0x59]
      , JInvokeSpecial "ghcjvm/hostffi/HostAsyncBox" "<init>" "()V"
      , JR [0x3A, 0x01]
      , JNew "java/util/concurrent/CountDownLatch"
      , JR [0x59]
      , JLdcInt 1
      , JInvokeSpecial "java/util/concurrent/CountDownLatch" "<init>" "(I)V"
      , JR [0x3A, 0x02]
      , JNew "ghcjvm/hostffi/HostAsyncCallback"
      , JR [0x59, 0x19, 0x01, 0x19, 0x02]
      , JInvokeSpecial "ghcjvm/hostffi/HostAsyncCallback" "<init>"
          "(Lghcjvm/hostffi/HostAsyncBox;Ljava/util/concurrent/CountDownLatch;)V"
      , JR [0x3A, 0x03]
      , JR [0x2A, 0x19, 0x03]
      , JInvokeVirtual "java/util/concurrent/CompletableFuture" "whenComplete"
          "(Ljava/util/function/BiConsumer;)Ljava/util/concurrent/CompletableFuture;"
      , JR [0x57]
      , JR [0x19, 0x02]
      , JInvokeVirtual "java/util/concurrent/CountDownLatch" "await" "()V"
      , JR [0x19, 0x01]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JIf JNonNull "EPATH"
      , JR [0x19, 0x01]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "v" "Ljava/lang/Object;"
      , JCheckCast "java/lang/Long"
      , JInvokeVirtual "java/lang/Long" "longValue" "()J"
      , JR [0xAD]
      , JLabel "EPATH"
      , JR [0x19, 0x01]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JR [0xBF]
      ]
      [] []
  , mkBranchMethod 0x0009 "sumLongs"
      "(Ljava/util/concurrent/CompletableFuture;Ljava/util/concurrent/CompletableFuture;)J"
      4 7
      [ LT_Ref "java/util/concurrent/CompletableFuture"
      , LT_Ref "java/util/concurrent/CompletableFuture"
      , LT_Ref "ghcjvm/hostffi/HostAsyncBox"
      , LT_Ref "ghcjvm/hostffi/HostAsyncBox"
      , LT_Ref "java/util/concurrent/CountDownLatch"
      , LT_Ref "ghcjvm/hostffi/HostAsyncCallback"
      , LT_Ref "ghcjvm/hostffi/HostAsyncCallback"
      ]
      [ JNew "ghcjvm/hostffi/HostAsyncBox"
      , JR [0x59]
      , JInvokeSpecial "ghcjvm/hostffi/HostAsyncBox" "<init>" "()V"
      , JR [0x3A, 0x02]
      , JNew "ghcjvm/hostffi/HostAsyncBox"
      , JR [0x59]
      , JInvokeSpecial "ghcjvm/hostffi/HostAsyncBox" "<init>" "()V"
      , JR [0x3A, 0x03]
      , JNew "java/util/concurrent/CountDownLatch"
      , JR [0x59]
      , JLdcInt 2
      , JInvokeSpecial "java/util/concurrent/CountDownLatch" "<init>" "(I)V"
      , JR [0x3A, 0x04]
      , JNew "ghcjvm/hostffi/HostAsyncCallback"
      , JR [0x59, 0x19, 0x02, 0x19, 0x04]
      , JInvokeSpecial "ghcjvm/hostffi/HostAsyncCallback" "<init>"
          "(Lghcjvm/hostffi/HostAsyncBox;Ljava/util/concurrent/CountDownLatch;)V"
      , JR [0x3A, 0x05]
      , JNew "ghcjvm/hostffi/HostAsyncCallback"
      , JR [0x59, 0x19, 0x03, 0x19, 0x04]
      , JInvokeSpecial "ghcjvm/hostffi/HostAsyncCallback" "<init>"
          "(Lghcjvm/hostffi/HostAsyncBox;Ljava/util/concurrent/CountDownLatch;)V"
      , JR [0x3A, 0x06]
      , JR [0x2A, 0x19, 0x05]
      , JInvokeVirtual "java/util/concurrent/CompletableFuture" "whenComplete"
          "(Ljava/util/function/BiConsumer;)Ljava/util/concurrent/CompletableFuture;"
      , JR [0x57]
      , JR [0x2B, 0x19, 0x06]
      , JInvokeVirtual "java/util/concurrent/CompletableFuture" "whenComplete"
          "(Ljava/util/function/BiConsumer;)Ljava/util/concurrent/CompletableFuture;"
      , JR [0x57]
      , JR [0x19, 0x04]
      , JInvokeVirtual "java/util/concurrent/CountDownLatch" "await" "()V"
      , JR [0x19, 0x02]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JIf JNonNull "EPATHA"
      , JR [0x19, 0x03]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JIf JNonNull "EPATHB"
      , JR [0x19, 0x02]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "v" "Ljava/lang/Object;"
      , JCheckCast "java/lang/Long"
      , JInvokeVirtual "java/lang/Long" "longValue" "()J"
      , JR [0x19, 0x03]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "v" "Ljava/lang/Object;"
      , JCheckCast "java/lang/Long"
      , JInvokeVirtual "java/lang/Long" "longValue" "()J"
      , JR [0x61, 0xAD]
      , JLabel "EPATHA"
      , JR [0x19, 0x02]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JR [0xBF]
      , JLabel "EPATHB"
      , JR [0x19, 0x03]
      , JGetField "ghcjvm/hostffi/HostAsyncBox" "e" "Ljava/lang/Throwable;"
      , JR [0xBF]
      ]
      [] []
  ]

-- ---------------------------------------------------------------
-- Kernel mains
-- ---------------------------------------------------------------

-- | J1: 'StringBuilder' + 'ArrayList' + 'HostRef' values stored inside
-- a Haskell ADT 'HaskellConPair', read back and printed.
k1MainClass :: JClass
k1MainClass = JClass 0x0021 "ghcjvm/hostffi/K1Main" "java/lang/Object" [] []
  [ mkMethod 0x0009 "main" "([Ljava/lang/String;)V" 8 8
      [ LT_Ref "[Ljava/lang/String;"
      , LT_Ref "java/lang/StringBuilder"
      , LT_Ref "java/lang/String"
      , LT_Ref "java/util/ArrayList"
      , LT_Ref "ghcjvm/hostffi/HaskellConPair"
      , LT_Ref "java/lang/String"
      , LT_Long
      , LT_Top
      ]
      [ JNew "java/lang/StringBuilder"
      , JR [0x59]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
      , JR [0x3A, 0x01]
      , JR [0x2B]
      , JLdcString "hello"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x57]
      , JR [0x2B]
      , JLdcString ", host-ffi!"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x57]
      , JR [0x2B]
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JR [0x3A, 0x02]
      , JNew "java/util/ArrayList"
      , JR [0x59]
      , JInvokeSpecial "java/util/ArrayList" "<init>" "()V"
      , JR [0x3A, 0x03]
      , JR [0x2D]
      , JNew "ghcjvm/hostffi/HostRef"
      , JR [0x59, 0x2C]
      , JInvokeSpecial "ghcjvm/hostffi/HostRef" "<init>"
          "(Ljava/lang/Object;)V"
      , JInvokeVirtual "java/util/ArrayList" "add"
          "(Ljava/lang/Object;)Z"
      , JR [0x57]
      , JR [0x2D]
      , JNew "ghcjvm/hostffi/HostRef"
      , JR [0x59]
      , JLdcLong 42
      , JInvokeStatic "java/lang/Long" "valueOf" "(J)Ljava/lang/Long;"
      , JInvokeSpecial "ghcjvm/hostffi/HostRef" "<init>"
          "(Ljava/lang/Object;)V"
      , JInvokeVirtual "java/util/ArrayList" "add"
          "(Ljava/lang/Object;)Z"
      , JR [0x57]
      , JNew "ghcjvm/hostffi/HaskellConPair"
      , JR [0x59]
      , JNew "ghcjvm/hostffi/HostRef"
      , JR [0x59, 0x2C]
      , JInvokeSpecial "ghcjvm/hostffi/HostRef" "<init>"
          "(Ljava/lang/Object;)V"
      , JNew "ghcjvm/hostffi/HostRef"
      , JR [0x59]
      , JLdcLong 42
      , JInvokeStatic "java/lang/Long" "valueOf" "(J)Ljava/lang/Long;"
      , JInvokeSpecial "ghcjvm/hostffi/HostRef" "<init>"
          "(Ljava/lang/Object;)V"
      , JInvokeSpecial "ghcjvm/hostffi/HaskellConPair" "<init>"
          "(Ljava/lang/Object;Ljava/lang/Object;)V"
      , JR [0x3A, 0x04]
      , JR [0x19, 0x04]
      , JGetField "ghcjvm/hostffi/HaskellConPair" "r0" "Ljava/lang/Object;"
      , JCheckCast "ghcjvm/hostffi/HostRef"
      , JGetField "ghcjvm/hostffi/HostRef" "target" "Ljava/lang/Object;"
      , JCheckCast "java/lang/String"
      , JR [0x3A, 0x05]
      , JR [0x19, 0x04]
      , JGetField "ghcjvm/hostffi/HaskellConPair" "r1" "Ljava/lang/Object;"
      , JCheckCast "ghcjvm/hostffi/HostRef"
      , JGetField "ghcjvm/hostffi/HostRef" "target" "Ljava/lang/Object;"
      , JCheckCast "java/lang/Long"
      , JInvokeVirtual "java/lang/Long" "longValue" "()J"
      , JR [0x37, 0x06]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JNew "java/lang/StringBuilder"
      , JR [0x59]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
      , JLdcString "J1:"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x19, 0x05]
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JLdcString "|"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x16, 0x06]
      , JInvokeStatic "java/lang/Long" "toString" "(J)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0xB1]
      ]
  ]

-- | J2: unsafe 'Math.multiplyExact'\/'Long.bitCount' plus safe
-- 'Long.parseLong' recovery (NumberFormatException caught, never
-- crashes; VirtualMachineError is never caught). 'Math.multiplyHigh'
-- has descriptor '(JJ)J' in the JDK, so the int-widening product's
-- high word is computed with 'multiplyExact(11, 2) == 22' instead.
k2MainClass :: JClass
k2MainClass = JClass 0x0021 "ghcjvm/hostffi/K2Main" "java/lang/Object" [] []
  [ mkBranchMethod 0x0009 "main" "([Ljava/lang/String;)V" 8 5
      [ LT_Ref "[Ljava/lang/String;"
      , LT_Int
      , LT_Int
      , LT_Ref "java/lang/StringBuilder"
      , LT_Top
      ]
      [ JLdcInt 11
      , JLdcInt 2
      , JInvokeStatic "java/lang/Math" "multiplyExact" "(II)I"
      , JR [0x3C]
      , JLdcLong 42
      , JInvokeStatic "java/lang/Long" "bitCount" "(J)I"
      , JR [0x3D]
      , JNew "java/lang/StringBuilder"
      , JR [0x59]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
      , JR [0x4E]
      , JLabel "TRY"
      , JLdcString "not-a-number"
      , JInvokeStatic "java/lang/Long" "parseLong"
          "(Ljava/lang/String;)J"
      , JR [0x58]
      , JR [0x2D]
      , JLdcString "J2:mult="
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x1B]
      , JInvokeStatic "java/lang/Integer" "toString"
          "(I)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JLdcString "|bits="
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x1C]
      , JInvokeStatic "java/lang/Integer" "toString"
          "(I)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JLdcString "|safe=UNEXPECTED"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x57]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JR [0x2D]
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0xB1]
      , JLabel "CATCH"
      , JR [0x3A, 0x04]
      , JR [0x2D]
      , JLdcString "J2:mult="
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x1B]
      , JInvokeStatic "java/lang/Integer" "toString"
          "(I)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JLdcString "|bits="
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x1C]
      , JInvokeStatic "java/lang/Integer" "toString"
          "(I)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JLdcString "|safe=RECOVERED:"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x19, 0x04]
      , JInvokeVirtual "java/lang/Object" "getClass"
          "()Ljava/lang/Class;"
      , JInvokeVirtual "java/lang/Class" "getSimpleName"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x57]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JR [0x2D]
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0xB1]
      ]
      [JCatch "TRY" "CATCH" "CATCH" "java/lang/NumberFormatException"]
      []
  ]

-- | J3: 'HsHandle' callback invoked 100 times through the registered
-- root, field reflection proving zero 'Closure' references,
-- 'close()', and post-close 'IllegalStateException'.
k3MainClass :: JClass
k3MainClass = JClass 0x0021 "ghcjvm/hostffi/K3Main" "java/lang/Object" [] []
  [ mkBranchMethod 0x0009 "main" "([Ljava/lang/String;)V" 8 9
      [ LT_Ref "[Ljava/lang/String;"
      , LT_Ref "ghcjvm/hostffi/HsHandle"
      , LT_Long
      , LT_Top
      , LT_Int
      , LT_Ref "[Ljava/lang/reflect/Field;"
      , LT_Ref "java/lang/reflect/Field"
      , LT_Int
      , LT_Top
      ]
      [ JInvokeStatic "ghcjvm/hostffi/HsHandle" "exportTriplePlus7"
          "()Lghcjvm/hostffi/HsHandle;"
      , JR [0x3A, 0x01]
      , JR [0x09]
      , JR [0x37, 0x02]
      , JLdcString "ghcjvm.hostffi.HsHandle"
      , JInvokeStatic "java/lang/Class" "forName"
          "(Ljava/lang/String;)Ljava/lang/Class;"
      , JR [0x3A, 0x05]
      , JR [0x19, 0x05]
      , JInvokeVirtual "java/lang/Class" "getDeclaredFields"
          "()[Ljava/lang/reflect/Field;"
      , JR [0x3A, 0x05]
      , JR [0x19, 0x05]
      , JR [0xBE]
      , JR [0x36, 0x07]
      , JR [0x19, 0x05, 0x03]
      , JR [0x32]
      , JR [0x3A, 0x06]
      , JLdcInt 0
      , JR [0x36, 0x04]
      , JLabel "RLOOP"
      , JR [0x15, 0x04, 0x15, 0x07]
      , JIf JICmpGe "REND"
      , JR [0x19, 0x05, 0x15, 0x04, 0x32, 0x3A, 0x06]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JNew "java/lang/StringBuilder"
      , JR [0x59]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
      , JLdcString "J3FIELD:"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x19, 0x06]
      , JInvokeVirtual "java/lang/reflect/Field" "getName"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JLdcString ":"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x19, 0x06]
      , JInvokeVirtual "java/lang/reflect/Field" "getType"
          "()Ljava/lang/Class;"
      , JInvokeVirtual "java/lang/Class" "getName"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0x84, 0x04, 0x01]
      , JGoto "RLOOP"
      , JLabel "REND"
      , JLdcInt 0
      , JR [0x36, 0x04]
      , JLabel "LOOP"
      , JR [0x15, 0x04]
      , JLdcInt 100
      , JIf JICmpGe "LDONE"
      , JR [0x2B, 0x15, 0x04, 0x85]
      , JInvokeVirtual "ghcjvm/hostffi/HsHandle" "invokeLong" "(J)J"
      , JR [0x16, 0x02, 0x61, 0x37, 0x02]
      , JR [0x84, 0x04, 0x01]
      , JGoto "LOOP"
      , JLabel "LDONE"
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JNew "java/lang/StringBuilder"
      , JR [0x59]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
      , JLdcString "J3SUM:"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x16, 0x02]
      , JInvokeStatic "java/lang/Long" "toString" "(J)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0x2B]
      , JInvokeVirtual "ghcjvm/hostffi/HsHandle" "close" "()V"
      , JLabel "TRY"
      , JR [0x2B, 0x04, 0x85]
      , JInvokeVirtual "ghcjvm/hostffi/HsHandle" "invokeLong" "(J)J"
      , JR [0x58]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JLdcString "J3:NOCLOSE-FAIL"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0xB1]
      , JLabel "CATCH"
      , JR [0x3A, 0x08]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JLdcString "J3:CLOSED:IllegalStateException"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0xB1]
      ]
      [JCatch "TRY" "CATCH" "CATCH" "java/lang/IllegalStateException"]
      []
  ]

-- | J4: async 'CompletableFuture' bridge — two suppliers composed
-- with @whenComplete@ parking on a @CountDownLatch@ (zero carrier
-- threads blocked while pending, no busy-spin, no blocking '.get()');
-- a failure resumes as the boxed @Throwable@, exact sum printed.
k4MainClass :: JClass
k4MainClass = JClass 0x0021 "ghcjvm/hostffi/K4Main" "java/lang/Object" [] []
  [ mkMethod 0x0009 "main" "([Ljava/lang/String;)V" 6 5
      [ LT_Ref "[Ljava/lang/String;"
      , LT_Ref "java/util/concurrent/CompletableFuture"
      , LT_Ref "java/util/concurrent/CompletableFuture"
      , LT_Long
      , LT_Top
      ]
      [ JNew "ghcjvm/hostffi/ConstSupplier"
      , JR [0x59]
      , JLdcLong 1000000
      , JInvokeSpecial "ghcjvm/hostffi/ConstSupplier" "<init>" "(J)V"
      , JInvokeStatic "java/util/concurrent/CompletableFuture" "supplyAsync"
          "(Ljava/util/function/Supplier;)Ljava/util/concurrent/CompletableFuture;"
      , JR [0x3A, 0x01]
      , JNew "ghcjvm/hostffi/ConstSupplier"
      , JR [0x59]
      , JLdcLong 2000000
      , JInvokeSpecial "ghcjvm/hostffi/ConstSupplier" "<init>" "(J)V"
      , JInvokeStatic "java/util/concurrent/CompletableFuture" "supplyAsync"
          "(Ljava/util/function/Supplier;)Ljava/util/concurrent/CompletableFuture;"
      , JR [0x3A, 0x02]
      , JR [0x2B, 0x2C]
      , JInvokeStatic "ghcjvm/hostffi/HostAsyncFiber" "sumLongs"
          "(Ljava/util/concurrent/CompletableFuture;Ljava/util/concurrent/CompletableFuture;)J"
      , JR [0x37, 0x03]
      , JGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , JNew "java/lang/StringBuilder"
      , JR [0x59]
      , JInvokeSpecial "java/lang/StringBuilder" "<init>" "()V"
      , JLdcString "J4:"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JR [0x16, 0x03]
      , JInvokeStatic "java/lang/Long" "toString" "(J)Ljava/lang/String;"
      , JInvokeVirtual "java/lang/StringBuilder" "append"
          "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
      , JInvokeVirtual "java/lang/StringBuilder" "toString"
          "()Ljava/lang/String;"
      , JInvokeVirtual "java/io/PrintStream" "println"
          "(Ljava/lang/String;)V"
      , JR [0xB1]
      ]
  ]

-- ---------------------------------------------------------------
-- Jar assembly
-- ---------------------------------------------------------------

kernelClass :: Kernel -> JClass
kernelClass KJ1 = k1MainClass
kernelClass KJ2 = k2MainClass
kernelClass KJ3 = k3MainClass
kernelClass KJ4 = k4MainClass

-- | All support classes as @(archive path, bytes)@ pairs.
buildHostSupportClasses :: Either String [(String, ByteString)]
buildHostSupportClasses = mapM emit named
  where
    named =
      [ (hostRefClass, "ghcjvm/hostffi/HostRef")
      , (conPairClass, "ghcjvm/hostffi/HaskellConPair")
      , (hsHandleClass, "ghcjvm/hostffi/HsHandle")
      , (constSupplierClass, "ghcjvm/hostffi/ConstSupplier")
      , (hostAsyncBoxClass, "ghcjvm/hostffi/HostAsyncBox")
      , (hostAsyncCallbackClass, "ghcjvm/hostffi/HostAsyncCallback")
      , (hostAsyncFiberClass, "ghcjvm/hostffi/HostAsyncFiber")
      ]
    emit (cls, name) = do
      bs <- emitClassFile cls
      Right (name ++ ".class", bs)

-- | Runnable '.jar' for one kernel: support classes plus the kernel
-- main, with 'Main-Class' manifest.
buildKernelJar :: Kernel -> Either String ByteString
buildKernelJar k = do
  support <- buildHostSupportClasses
  mainBytes <- emitClassFile (kernelClass k)
  let entries = support ++ [(kernelMainClass k ++ ".class", mainBytes)]
  case writeJar (Just (dotify (kernelMainClass k))) entries of
    Left err -> Left ("jvm-host-ffi: " ++ err)
    Right jar -> Right jar
  where
    dotify = map (\c -> if c == '/' then '.' else c)

-- ---------------------------------------------------------------
-- Host-signature lowering + capability gates (ADR 0032 §2/§3)
-- ---------------------------------------------------------------

-- Note [Host-VM FFI Signature Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Target-neutral 'HostSig' declarations lower to JVM method
-- descriptors through one fail-closed front door: the capability
-- gate (default-closed without '-fallow-java-ffi', ADR 0032 §3),
-- the owner allowlist scope, and the unconditional 'INV-HEAP-005'
-- closure-type refusal all run before any descriptor is produced.
-- Allowlist matching reuses
-- 'HostVmFfiVerifier.matchJavaAllowlist' so lowering and manifest
-- verification ('verifyManifest') can never disagree on scope; the
-- strict 'Data.List.foldl'' disjunction below keeps long
-- allowlists constant-space. All three calling modes ('HostUnsafe',
-- 'HostSafe', 'HostAsync') lower identically here: parking and
-- capability discipline are enforced by the emitted code, not the
-- descriptor.
-- See Note [Host-VM FFI Signature Lowering].

-- | JVM carrier of a registered Haskell callback root (ADR 0032 §1).
jvmHsHandleClass :: String
jvmHsHandleClass = "ghcjvm/hostffi/HsHandle"

-- | JVM carrier of an 'HTAsync' payload (erased, as in Java generics).
jvmFutureClass :: String
jvmFutureClass = "java/util/concurrent/CompletableFuture"

-- | Normalize a host class owner to JVM internal (slash) spelling,
-- refusing empty, descriptor-hostile, or runtime-private names.
jvmClassName :: String -> Either String String
jvmClassName c
  | null c = Left "jvm-host-ffi: empty host class owner"
  | any (`elem` ";[()<>") c =
      Left ("jvm-host-ffi: owner '" ++ c
        ++ "' is not a JVM internal class name")
  | otherwise = case filter (`isInfixOf` c) forbiddenClosureTokens of
      (bad : _) -> Left ("jvm-host-ffi: owner '" ++ c
        ++ "' mentions runtime-private type '" ++ bad
        ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")
      [] -> Right (map slash c)
  where
    slash '.' = '/'
    slash x = x

-- | Lower one host type to its JVM field/method descriptor fragment.
-- 'HTAsync' erases to the future carrier (the payload is validated
-- recursively); raw closures are refused unconditionally.
hostTypeToJvmDesc :: HostType -> Either String String
hostTypeToJvmDesc HTInt32 = Right "I"
hostTypeToJvmDesc HTInt64 = Right "J"
hostTypeToJvmDesc HTDouble = Right "D"
hostTypeToJvmDesc HTBool = Right "Z"
hostTypeToJvmDesc HTString = Right "Ljava/lang/String;"
hostTypeToJvmDesc HTVoid = Right "V"
hostTypeToJvmDesc (HTObject c) = do
  slash <- jvmClassName c
  Right ("L" ++ slash ++ ";")
hostTypeToJvmDesc HTJSVal = Right "Ljava/lang/Object;"
hostTypeToJvmDesc (HTHsHandle _) = Right ("L" ++ jvmHsHandleClass ++ ";")
hostTypeToJvmDesc (HTAsync inner) = case inner of
  HTAsync _ ->
    Left "jvm-host-ffi: nested Async(Async(..)) is not shippable"
  _ -> do
    _ <- hostTypeToJvmDesc inner
    Right ("L" ++ jvmFutureClass ++ ";")
hostTypeToJvmDesc (HTRawClosureForbidden c) =
  Left ("jvm-host-ffi: raw closure type '" ++ c
    ++ "' can never cross into Java (INV-HEAP-005)")

-- | Lower one host signature to its JVM method descriptor. 'HTVoid'
-- is valid only in return position (JVMS §4.3.3).
hostSigToJvmDesc :: HostSig -> Either String String
hostSigToJvmDesc (HostSig ps r) = do
  mapM_ rejectVoidParam ps
  pds <- mapM hostTypeToJvmDesc ps
  rd <- hostTypeToJvmDesc r
  Right ("(" ++ concat pds ++ ")" ++ rd)
  where
    rejectVoidParam HTVoid =
      Left "jvm-host-ffi: Void is only valid in return position (JVMS §4.3.3)"
    rejectVoidParam _ = Right ()

-- | Capability-gate scope check: an empty allowlist admits every
-- owner the capability flag admits; otherwise one glob must match.
checkJvmAllowlist :: HostFfiPolicy -> String -> String -> Either String ()
checkJvmAllowlist pol owner what = case hfpJavaAllowlist pol of
  [] -> Right ()
  allow
    | foldLeftStrict (\found e -> found || matchJavaAllowlist [e] owner)
        False allow -> Right ()
    | otherwise -> Left ("host-vm-ffi: " ++ what ++ " references '"
        ++ owner ++ "' outside --java-allowlist")

-- | Refuse runtime-private closure tokens in free-form host text.
checkJvmText :: String -> String -> Either String ()
checkJvmText s what = case filter (`isInfixOf` s) forbiddenClosureTokens of
  [] -> Right ()
  (bad : _) -> Left ("jvm-host-ffi: " ++ what
    ++ " mentions runtime-private type '" ++ bad
    ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Refuse empty or closure-private host member names.
checkJvmMember :: HostMemberKind -> String -> Either String ()
checkJvmMember HMKConstructor _ = Right ()
checkJvmMember (HMKStaticMethod m) what = checkJvmMemberName m what
checkJvmMember (HMKVirtualMethod m) what = checkJvmMemberName m what
checkJvmMember (HMKInterfaceMethod m) what = checkJvmMemberName m what
checkJvmMember (HMKGetField f) what = checkJvmMemberName f what
checkJvmMember (HMKSetField f) what = checkJvmMemberName f what

checkJvmMemberName :: String -> String -> Either String ()
checkJvmMemberName m what
  | null m = Left ("jvm-host-ffi: " ++ what ++ " names an empty host member")
  | otherwise = checkJvmText m what

-- | Member-kind rules the descriptor alone cannot express: JVM
-- @\<init\>@ descriptors return @V@ (the reference comes from @new@),
-- and a field load cannot produce @Void@.
checkJvmMemberSig :: HostMemberKind -> HostSig -> Either String ()
checkJvmMemberSig HMKConstructor (HostSig _ r) = case r of
  HTVoid -> Right ()
  _ -> Left "jvm-host-ffi: constructor imports must declare Void return (JVM <init> descriptors return V)"
checkJvmMemberSig (HMKGetField f) (HostSig _ r) = case r of
  HTVoid ->
    Left ("jvm-host-ffi: getfield '" ++ f ++ "' cannot load Void")
  _ -> Right ()
checkJvmMemberSig _ _ = Right ()

-- | Gate one @foreign import jvm@ declaration: JVM target, Java
-- capability, owner allowlist, closure refusal, then a clean
-- lowering of the full signature.
checkJvmHostImport
  :: HostFfiPolicy -> HostImportDecl -> Either String HostImportDecl
checkJvmHostImport pol d = do
  let what = "import " ++ hidHsName d
  if hidTarget d /= HostJvm
    then Left ("jvm-host-ffi: " ++ what
      ++ " does not target the JVM (needs HostJvm)")
    else Right ()
  if hfpAllowJavaFfi pol
    then Right ()
    else Left ("host-vm-ffi: " ++ what
      ++ " requires -fallow-java-ffi (Java host FFI is default-closed)")
  checkJvmAllowlist pol (hidOwner d) what
  checkJvmText (hidOwner d) what
  checkJvmMember (hidMember d) what
  _ <- jvmClassName (hidOwner d)
  _ <- hostSigToJvmDesc (hidSig d)
  checkJvmMemberSig (hidMember d) (hidSig d)
  Right d

-- | Lower one gated @foreign import jvm@ declaration to its
-- @(owner, member, descriptor)@ triple for @new@\/@invokestatic@\/
-- @invokevirtual@\/@invokeinterface@\/field import sites.
lowerJvmHostImport
  :: HostFfiPolicy -> HostImportDecl -> Either String (String, String, String)
lowerJvmHostImport pol d = do
  _ <- checkJvmHostImport pol d
  owner <- jvmClassName (hidOwner d)
  desc <- hostSigToJvmDesc (hidSig d)
  Right (owner, jvmMemberName (hidMember d), desc)
  where
    jvmMemberName HMKConstructor = "<init>"
    jvmMemberName (HMKStaticMethod m) = m
    jvmMemberName (HMKVirtualMethod m) = m
    jvmMemberName (HMKInterfaceMethod m) = m
    jvmMemberName (HMKGetField f) = f
    jvmMemberName (HMKSetField f) = f

-- | Gate one @foreign export jvm@ declaration: JVM target, Java
-- capability, owner allowlist, and closure refusal on every
-- host-visible name (the Haskell type itself stays opaque here and
-- crosses only behind a registered 'HsHandle').
checkJvmHostExport
  :: HostFfiPolicy -> HostExportDecl -> Either String HostExportDecl
checkJvmHostExport pol e = do
  let what = "export " ++ hedHsName e
  if hedTarget e /= HostJvm
    then Left ("jvm-host-ffi: " ++ what
      ++ " does not target the JVM (needs HostJvm)")
    else Right ()
  if hfpAllowJavaFfi pol
    then Right ()
    else Left ("host-vm-ffi: " ++ what
      ++ " requires -fallow-java-ffi (Java host FFI is default-closed)")
  checkJvmAllowlist pol (hedOwner e) what
  checkJvmText (hedOwner e) what
  checkJvmMemberName (hedMethod e) what
  Right e

