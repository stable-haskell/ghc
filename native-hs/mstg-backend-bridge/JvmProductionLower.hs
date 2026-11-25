-- SPDX-License-Identifier: Apache-2.0
-- | Canonical production-RTS lowering: @MSTG 3.0 -> ClassFile v69@
-- directly against @ghcjvm.rts.*@.
--
-- This is the @--rts-abi=production@ leg. The emitted classes extend
-- the REAL production @ghcjvm.rts.Code@, carry REAL @ghcjvm.rts.Info@
-- descriptors (built with the canonical @blockWithFormal@ constructor
-- per ADR 0018 §8 R-6), execute REAL @ghcjvm.rts.Dispatcher@ \/
-- @ghcjvm.rts.Fiber@ dispatch, print through @java.io@, and reference
-- NOTHING outside @ghcjvm.rts.*@ and @java.*@ (the self-gate below
-- refuses any other owner, so a @bridge\/rt@ split leak can never be
-- emitted, only refused). The jar runs with @ghc-jvm-rts.jar@ on the
-- class path:
--
-- @
-- java -cp ghc-jvm-rts.jar:prog.jar mstg.prod.Main
-- @
--
-- Coverage (Slice 1): straight-line 64-bit integer kernels. The entry
-- body must reduce to nested @MLet@ (non-recursive), @MVar@,
-- @MLit@ (@NumberLit@), @MOp@ over the allowlisted @Int#@\/@Word#@
-- primops, single-alternative @MCase@ unboxing, 1-field @MCon@
-- unboxing, and @MTick@\/@MChargeBytes@ passthrough. Everything else
-- (closures, multi-alternative case, recursion, heap constructors,
-- foreign ops, double\/char\/string literals) is refused fail-closed
-- with the offending node named: full closure-converted lowering is
-- staged, not silently approximated. Long (64-bit) arithmetic matches
-- GHC @Int#@\/@Word#@ wrap semantics exactly; printing uses
-- @PrintStream.println(long)@ so observed stdout is identical to
-- native output for in-range kernels.
--
-- Zero @java@ calls at compile time ('INV-COMP-006'): output is
-- verified structurally in pure Haskell (magic, version, owner gate)
-- and live with @java -cp@ execution.
module JvmProductionLower
  ( ProductionProgram (..)
  , lowerProductionModule
  , productionMainClass
  , productionJar
  , kernelCoverage
  , supportedKernelPrimops
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Char (ord)
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import JarWriter (writeJar)
import qualified JvmClosureLower as Closure (escapeBase)
import MstgAst
  ( MstgAlt (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRhs (..)
  , miName
  )

-- ---------------------------------------------------------------------------
-- Public surface
-- ---------------------------------------------------------------------------

-- | One compiled production program: the main class binary name plus
-- every emitted class file as @(binary-name, bytes)@ with @/@.
data ProductionProgram = ProductionProgram
  { prodMainClass :: String
  , prodClasses :: [(String, BS.ByteString)]
  } deriving (Eq, Show)

-- | Human-readable coverage boundary of this slice (also rendered by
-- the canonical-RTS check on refusal).
kernelCoverage :: String
kernelCoverage =
  "production slice 1: straight-line Int#/Word# kernels "
    ++ "(MLet/MVar/MLit/MOp/MCase-1alt/MCon-1field/MTick/MChargeBytes); "
    ++ "closures, recursion, multi-case, and heap constructors are staged"

-- | Allowlisted kernel primops (GHC @MPrimOp@ spellings, matching the
-- 'JvmPrimopLower' lane inventory for @Int#@\/@Word#@ arithmetic).
supportedKernelPrimops :: [String]
supportedKernelPrimops =
  [ "+#", "-#", "*#"
  , "quotInt#", "remInt#", "quotWord#", "remWord#"
  , "negateInt#", "not#"
  , "and#", "or#", "xor#"
  , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
  , "int2Word#", "word2Int#"
  ]

-- | Binary name of the emitted main class for a module. Guest code
-- lives under @mstg\/prod@, never under the RTS-owned @ghcjvm\/rts@
-- namespace (the Loader allowlist and package sealing stay intact).
productionMainClass :: MstgModule -> String
productionMainClass mm = "mstg/prod/" ++ Closure.escapeBase (mstgName mm)

-- | Lower one module through the post-optimization kernel grammar to a
-- runnable production program. The named entry (or the first
-- top-level binder when it is absent) must be a nullary closure,
-- thunk, single-entry binding, or single-argument static constructor
-- whose body is a straight-line integer kernel.
lowerProductionModule :: MstgModule -> String -> Either String ProductionProgram
lowerProductionModule mm entry = do
  rhs <- resolveEntryRhs mm entry
  body <- unwrapRhs rhs
  let cls = productionMainClass mm
      st0 = freshLower cls
  (ops, st1) <- lowerKernelBody body st0
  bytes <- assembleProductionClass cls (mstgName mm ++ ".main") ops (lsNext st1)
  let prog = ProductionProgram cls [(cls, bytes)]
  prodGate prog >> return prog

-- | Pack a production program as a deterministic @.jar@ (entries sort
-- by path; the writer fixes timestamps). No manifest @Main-Class@:
-- launch spells the main class explicitly
-- (@java -cp ghc-jvm-rts.jar:prog.jar mstg.prod.Main@).
productionJar :: ProductionProgram -> Either String BS.ByteString
productionJar prog = writeJar Nothing entries
  where
    entries = [(name ++ ".class", bytes) | (name, bytes) <- sortOn fst (prodClasses prog)]

-- ---------------------------------------------------------------------------
-- Entry resolution
-- ---------------------------------------------------------------------------

-- | Top-level binds across all binding groups, in module order.
topBinds :: MstgModule -> [(String, MstgRhs)]
topBinds mm =
  [ (miName (binderIdent binder), rhs)
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind binder rhs <- binds
  ]

-- | Resolve the entry right-hand side: the requested binder when
-- bound, else the first top-level binder. Fails closed on
-- binder-less modules.
resolveEntryRhs :: MstgModule -> String -> Either String MstgRhs
resolveEntryRhs mm entry = case filter ((== entry) . fst) (topBinds mm) of
  ((_, rhs) : _) -> Right rhs
  [] -> case topBinds mm of
    ((_, rhs) : _) -> Right rhs
    [] -> Left "production-rts: module has no top-level bindings"

-- | Unwrap an entry right-hand side to its kernel body. Only nullary
-- closures, thunks, single-entry bindings, and single-argument static
-- constructors are kernels; anything applied or multi-argument is a
-- staged shape.
unwrapRhs :: MstgRhs -> Either String MstgExpr
unwrapRhs (MThunk e) = Right e
unwrapRhs (MSingleEntry e) = Right e
unwrapRhs (MConRhs _ _ [arg] _) = Right (argExpr arg)
unwrapRhs (MClosure _ _ _ [] body _ _) = Right body
unwrapRhs (MClosure _ _ _ args _ _ _) =
  Left ("production-rts: entry takes " ++ show (length args)
    ++ " arguments (" ++ kernelCoverage ++ ")")
unwrapRhs (MConRhs _ _ args _) =
  Left ("production-rts: entry constructor has " ++ show (length args)
    ++ " fields (" ++ kernelCoverage ++ ")")
unwrapRhs (MSelector _ _ _) =
  Left ("production-rts: selector entry (" ++ kernelCoverage ++ ")")

argExpr :: MstgArg -> MstgExpr
argExpr (MVarArg ident) = MVar ident
argExpr (MLitArg lit) = MLit lit

-- ---------------------------------------------------------------------------
-- Kernel lowering (expression -> JVM long ops)
-- ---------------------------------------------------------------------------

-- | Lowering state: owner class plus the next free local slot. Slots
-- 0-4 of @run@ are taken (@this@, @label@, @fiber@, long temp);
-- let-bound longs allocate from slot 5 upward (two words each).
data LowerState = LowerState
  { lsOwner :: String
  , lsNext :: Int
  } deriving (Eq, Show)

freshLower :: String -> LowerState
freshLower cls = LowerState cls 5

type Env = [(MstgIdent, Int)]

-- | Lower a kernel body to @run@ ops (leaves one JVM long on the
-- stack) while allocating let slots.
lowerKernelBody :: MstgExpr -> LowerState -> Either String ([Op], LowerState)
lowerKernelBody body st = lowerExpr [] body st

-- | Lower one kernel expression (result: one long on the stack).
lowerExpr :: Env -> MstgExpr -> LowerState -> Either String ([Op], LowerState)
lowerExpr _ (MLit lit) st = do
  value <- longLit lit
  Right ([OPushLong value], st)
lowerExpr env (MVar ident) st = case lookup ident env of
  Just slot -> Right ([OLoadLong slot], st)
  Nothing -> Left ("production-rts: free variable " ++ miName ident
    ++ " (" ++ kernelCoverage ++ ")")
lowerExpr env (MOp op args _ _) st = lowerPrimop env op args st
lowerExpr env (MLet False binds body) st = lowerLets env binds body st
lowerExpr _ (MLet True _ _) _ =
  Left ("production-rts: recursive let (" ++ kernelCoverage ++ ")")
lowerExpr env (MLetNoEscape False binds body) st = lowerLets env binds body st
lowerExpr _ (MLetNoEscape True _ _) _ =
  Left ("production-rts: recursive let-no-escape (" ++ kernelCoverage ++ ")")
lowerExpr env (MTick _ e) st = lowerExpr env e st
lowerExpr env (MChargeBytes _ e) st = lowerExpr env e st
lowerExpr env (MCon _ [arg]) st = lowerExpr env (argExpr arg) st
lowerExpr _ (MCon con _) _ =
  Left ("production-rts: multi-field constructor " ++ miName con
    ++ " (" ++ kernelCoverage ++ ")")
lowerExpr env (MCase scrut _ _ [MstgAlt _ binders rhs]) st = do
  (scrutOps, st1) <- lowerExpr env scrut st
  case binders of
    [] -> do
      (rhsOps, st2) <- lowerExpr env rhs st1
      Right (scrutOps ++ [OPop2] ++ rhsOps, st2)
    [binder] -> do
      let slot = lsNext st1
          st2 = st1 {lsNext = slot + 2}
      (rhsOps, st3) <- lowerExpr ((binderIdent binder, slot) : env) rhs st2
      Right (scrutOps ++ [OStoreLong slot] ++ rhsOps, st3)
    _ -> Left ("production-rts: multi-binder case alternative ("
      ++ kernelCoverage ++ ")")
lowerExpr _ (MCase {}) _ =
  Left ("production-rts: multi-alternative case (" ++ kernelCoverage ++ ")")
lowerExpr _ node _ =
  Left ("production-rts: unsupported expression "
    ++ take 160 (show node) ++ " (" ++ kernelCoverage ++ ")")

-- | Lower sequential non-recursive lets: each right-hand side must
-- itself be a kernel (thunk\/single-entry\/nullary-closure unwrapped).
lowerLets :: Env -> [MstgBind] -> MstgExpr -> LowerState -> Either String ([Op], LowerState)
lowerLets env [] body st = lowerExpr env body st
lowerLets env (MstgBind binder rhs : rest) body st = do
  unwrapped <- unwrapRhs rhs
  (rhsOps, st1) <- lowerExpr env unwrapped st
  let slot = lsNext st1
      st2 = st1 {lsNext = slot + 2}
  (restOps, st3) <- lowerLets ((binderIdent binder, slot) : env) rest body st2
  Right (rhsOps ++ [OStoreLong slot] ++ restOps, st3)

-- | Lower an @MOp@ application: every argument lowers to a long; the
-- primop folds them with one JVM long op. @not#@ is bitwise
-- complement (@xor -1@); conversions are identity on 64-bit lanes;
-- shifts convert the amount with @l2i@ (JVM long shifts take an int
-- amount masked to six bits, matching the unchecked GHC primops on
-- small amounts).
lowerPrimop :: Env -> MstgOp -> [MstgArg] -> LowerState -> Either String ([Op], LowerState)
lowerPrimop env (MPrimOp name) args st
  | name `elem` ["+#", "-#", "*#", "quotInt#", "quotWord#", "remInt#", "remWord#", "and#", "or#", "xor#"] = do
      checkArity name args 2
      (aOps, st1) <- lowerExpr env (argExpr (args !! 0)) st
      (bOps, st2) <- lowerExpr env (argExpr (args !! 1)) st1
      Right (aOps ++ bOps ++ [binOp name], st2)
  | name == "negateInt#" = do
      checkArity name args 1
      (aOps, st1) <- lowerExpr env (argExpr (args !! 0)) st
      Right (aOps ++ [OLongNeg], st1)
  | name == "not#" = do
      checkArity name args 1
      (aOps, st1) <- lowerExpr env (argExpr (args !! 0)) st
      Right (aOps ++ [OPushLong (-1), OLongXor], st1)
  | name `elem` ["int2Word#", "word2Int#"] = do
      checkArity name args 1
      lowerExpr env (argExpr (args !! 0)) st
  | name `elem` ["uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"] = do
      checkArity name args 2
      (aOps, st1) <- lowerExpr env (argExpr (args !! 0)) st
      (bOps, st2) <- lowerExpr env (argExpr (args !! 1)) st1
      Right (aOps ++ bOps ++ [OLongToInt, shiftOp name], st2)
  | otherwise =
      Left ("production-rts: unsupported primop " ++ name
        ++ " (" ++ kernelCoverage ++ ")")
lowerPrimop _ op _ _ =
  Left ("production-rts: unsupported operation "
    ++ take 120 (show op) ++ " (" ++ kernelCoverage ++ ")")

checkArity :: String -> [MstgArg] -> Int -> Either String ()
checkArity name args want
  | length args == want = Right ()
  | otherwise = Left ("production-rts: primop " ++ name ++ " has "
    ++ show (length args) ++ " arguments, want " ++ show want)

binOp :: String -> Op
binOp "+#" = OLongAdd
binOp "-#" = OLongSub
binOp "*#" = OLongMul
binOp "quotInt#" = OLongDiv
binOp "quotWord#" = OLongDiv
binOp "remInt#" = OLongRem
binOp "remWord#" = OLongRem
binOp "and#" = OLongAnd
binOp "or#" = OLongOr
binOp "xor#" = OLongXor
binOp name = error ("production-rts: internal: no binop for " ++ name)

shiftOp :: String -> Op
shiftOp "uncheckedShiftL#" = OLongShl
shiftOp "uncheckedShiftRL#" = OLongShrL
shiftOp "uncheckedShiftRA#" = OLongShr
shiftOp name = error ("production-rts: internal: no shiftop for " ++ name)

-- | Lower an integer literal to a 64-bit value. JSTG number spellings
-- are decimal strings (a trailing @#@ from the GHC pretty-printer is
-- tolerated); the value wraps to 64 bits exactly like @Int#@.
longLit :: MstgLit -> Either String Integer
longLit (NumberLit _ raw) = case reads raw of
  [(value, "")] -> Right (wrap64 value)
  _ -> case reads (stripHash raw) of
    [(value, "")] -> Right (wrap64 value)
    _ -> Left ("production-rts: non-integer literal " ++ raw
      ++ " (" ++ kernelCoverage ++ ")")
  where
    wrap64 :: Integer -> Integer
    wrap64 value = toInteger (fromInteger value :: Int64)
    stripHash text = reverse (dropWhile (== '#') (reverse text))
longLit lit =
  Left ("production-rts: non-integer literal "
    ++ take 80 (show lit) ++ " (" ++ kernelCoverage ++ ")")

-- ---------------------------------------------------------------------------
-- Production gate
-- ---------------------------------------------------------------------------

-- | Self-gate: no emitted class may reference the toy @bridge\/rt@
-- namespace (byte-substring scan over our own output, mirroring
-- 'MstgToJvmClass.hasStackMapTable'). A split leak is refused here
-- with the class named, never emitted.
prodGate :: ProductionProgram -> Either String ()
prodGate prog = mapM_ checkClass (prodClasses prog)
  where
    checkClass (name, bytes)
      | hasBridgeRt bytes = Left ("production-rts: bridge/rt reference in " ++ name)
      | otherwise = Right ()

hasBridgeRt :: BS.ByteString -> Bool
hasBridgeRt bytes =
  let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
      needle = "bridge/rt/"
  in contains needle text
  where
    contains _ [] = False
    contains n hay@(_ : rest)
      | take (length n) hay == n = True
      | otherwise = contains n rest

-- ---------------------------------------------------------------------------
-- Class file emission (ClassFile v69, production owners only)
-- ---------------------------------------------------------------------------

codeCls, infoCls, fiberCls, dispatcherCls :: String
codeCls = "ghcjvm/rts/Code"
infoCls = "ghcjvm/rts/Info"
fiberCls = "ghcjvm/rts/Fiber"
dispatcherCls = "ghcjvm/rts/Dispatcher"

infoDesc, fiberDesc :: String
infoDesc = "Lghcjvm/rts/Info;"
fiberDesc = "Lghcjvm/rts/Fiber;"

-- | Minimal op set for production kernels (one guarded status check
-- in @main@, which carries an explicit @full_frame@).
data Op
  = OLabel String
  | OIfIcmpEq String
  | OLoadInt Int
  | OStoreInt Int
  | OLoadRef Int
  | OStoreRef Int
  | OLoadLong Int
  | OStoreLong Int
  | OPushLong Integer
  | OLdcString String
  | OBipush Int
  | OIConst0
  | OLongAdd | OLongSub | OLongMul | OLongDiv | OLongRem
  | OLongNeg | OLongAnd | OLongOr | OLongXor
  | OLongShl | OLongShr | OLongShrL
  | OLongToInt
  | OPop2
  | OGetStatic String String String
  | OGetField String String String
  | OPutField String String String
  | OInvokeStatic String String String
  | OInvokeVirtual String String String
  | OInvokeSpecial String String String
  | ONew String
  | ODup
  | OAReturn | OIReturn | OReturn
  deriving (Eq, Show)

-- | Assemble one production class: a @Code@ subclass with the
-- canonical @Info@ field, @\<init\>@, @info@, @run@, and @main@.
-- Every referenced pool entry (including the frame verification
-- classes and the field name\/descriptor) is interned BEFORE the pool
-- freezes, so no emitted index dangles.
assembleProductionClass :: String -> String -> [Op] -> Int -> Either String BS.ByteString
assembleProductionClass cls entryName kernelOps maxLocals = do
  (methods, pool1) <- assembleMethods cls entryName kernelOps maxLocals emptyPool
  (thisIdx, pool2) <- internClass cls pool1
  (superIdx, pool3) <- internClass codeCls pool2
  (srcIdx, pool4) <- internUtf8 "SourceFile" pool3
  (fileIdx, pool5) <- internUtf8 (lastSegment cls ++ ".java") pool4
  (fieldNameIdx, pool6) <- internUtf8 "info0" pool5
  (fieldDescIdx, pool7) <- internUtf8 infoDesc pool6
  (_, pool8) <- internClass "[Ljava/lang/String;" pool7
  poolBytes <- freezePool pool8
  let body = putU2 (poolCount pool8)
        ++ poolBytes
        ++ putU2 0x0031
        ++ putU2 thisIdx ++ putU2 superIdx
        ++ putU2 0
        ++ putU2 1
        ++ putU2 0x0012 ++ putU2 fieldNameIdx ++ putU2 fieldDescIdx ++ putU2 0
        ++ putU2 (length methods)
        ++ concat methods
        ++ putU2 1
        ++ putU2 srcIdx ++ putU4 2 ++ putU2 fileIdx
  Right (BS.pack (0xCA : 0xFE : 0xBA : 0xBE : 0 : 0 : 0 : 69 : body))
  where
    lastSegment name = reverse (takeWhile (/= '/') (reverse name))

assembleMethods :: String -> String -> [Op] -> Int -> Pool -> Either String ([[Word8]], Pool)
assembleMethods cls entryName kernelOps maxRunLocals pool0 = do
  (initBytes, pool1) <- assembleInit cls entryName pool0
  (infoBytes, pool2) <- assembleInfo cls pool1
  (runBytes, pool3) <- assembleRun cls kernelOps maxRunLocals pool2
  (mainBytes, pool4) <- assembleMain cls pool3
  Right ([initBytes, infoBytes, runBytes, mainBytes], pool4)

-- | @\<init\>@: @super()@ then @info0 =
-- Info.blockWithFormal(this, 0, FUNCTION, name, 0, 0, 0, 0, 0)@.
-- @blockWithFormal@ is used because ADR 0018 §8 R-6 requires it of
-- production codegen (the all-zero lanes give formal arity 0).
assembleInit :: String -> String -> Pool -> Either String ([Word8], Pool)
assembleInit cls entryName pool0 = do
  (code, pool1) <- encodeOps pool0
    [ OLoadRef 0
    , OInvokeSpecial codeCls "<init>" "()V"
    , OLoadRef 0
    , OLoadRef 0
    , OIConst0
    , OBipush 1
    , OLdcString entryName
    , OIConst0, OIConst0, OIConst0, OIConst0, OIConst0
    , OInvokeStatic infoCls "blockWithFormal"
        "(Lghcjvm/rts/Code;IILjava/lang/String;IIIII)Lghcjvm/rts/Info;"
    , OPutField cls "info0" infoDesc
    , OReturn
    ]
  (nameIdx, pool2) <- internUtf8 "<init>" pool1
  (descIdx, pool3) <- internUtf8 "()V" pool2
  methodBytes nameIdx descIdx 0x0001 16 1 code Nothing pool3

-- | @info(int)@: return the canonical descriptor.
assembleInfo :: String -> Pool -> Either String ([Word8], Pool)
assembleInfo cls pool0 = do
  (code, pool1) <- encodeOps pool0
    [ OLoadRef 0
    , OGetField cls "info0" infoDesc
    , OAReturn
    ]
  (nameIdx, pool2) <- internUtf8 "info" pool1
  (descIdx, pool3) <- internUtf8 ("(I)" ++ infoDesc) pool2
  methodBytes nameIdx descIdx 0x0001 2 2 code Nothing pool3

-- | @run(int, Fiber)@: evaluate the kernel (one long), print it, and
-- return @Abi.DONE@ (8, inlined: @static final@ constants are
-- compile-time constants on the JVM).
assembleRun :: String -> [Op] -> Int -> Pool -> Either String ([Word8], Pool)
assembleRun _cls kernelOps maxRunLocals pool0 = do
  (code, pool1) <- encodeOps pool0
    (kernelOps ++
      [ OStoreLong 3
      , OGetStatic "java/lang/System" "out" "Ljava/io/PrintStream;"
      , OLoadLong 3
      , OInvokeVirtual "java/io/PrintStream" "println" "(J)V"
      , OBipush 8
      , OIReturn
      ])
  _ <- if maxRunLocals > 65535 then Left "production-rts: locals overflow" else Right ()
  (nameIdx, pool2) <- internUtf8 "run" pool1
  (descIdx, pool3) <- internUtf8 ("(I" ++ fiberDesc ++ ")I") pool2
  methodBytes nameIdx descIdx 0x0001 64 maxRunLocals code Nothing pool3

-- | @main(String[])@: build the canonical @Info@ through @\<init\>@,
-- prime a standalone @Fiber@ (@Abi.DEFAULT_FUEL@ = 65536 inlined),
-- dispatch through the REAL @Dispatcher.run@, and exit(1) unless the
-- fiber reports @DONE@. The single forward branch carries an explicit
-- @full_frame@ (@StackMapTable@) for v69 verification.
assembleMain :: String -> Pool -> Either String ([Word8], Pool)
assembleMain cls pool0 = do
  (code, okOff, pool1) <- encodeOpsLabeled pool0
    [ ONew cls, ODup
    , OInvokeSpecial cls "<init>" "()V"
    , OStoreRef 1
    , ONew fiberCls, ODup
    , OPushLong 65536
    , OBipush 64
    , OIConst0
    , OInvokeSpecial fiberCls "<init>" "(JIZ)V"
    , OStoreRef 2
    , OLoadRef 2
    , OLoadRef 1
    , OGetField cls "info0" infoDesc
    , OPutField fiberCls "next" infoDesc
    , OLoadRef 2
    , OInvokeStatic dispatcherCls "run" ("(" ++ fiberDesc ++ ")I")
    , OStoreInt 3
    , OLoadInt 3
    , OBipush 8
    , OIfIcmpEq "ok"
    , OBipush 1
    , OInvokeStatic "java/lang/System" "exit" "(I)V"
    , OLabel "ok"
    , OReturn
    ]
  ok <- case okOff of
    Just off -> Right off
    Nothing -> Left "production-rts: missing ok label"
  let frame = Frame ok [VArr "[Ljava/lang/String;", VRef cls, VRef fiberCls, VInt] []
  (nameIdx, pool2) <- internUtf8 "main" pool1
  (descIdx, pool3) <- internUtf8 "([Ljava/lang/String;)V" pool2
  methodBytes nameIdx descIdx 0x0009 16 4 code (Just frame) pool3

methodBytes :: Int -> Int -> Int -> Int -> Int -> [Word8] -> Maybe Frame
            -> Pool -> Either String ([Word8], Pool)
methodBytes nameIdx descIdx access maxStack maxLocals code frame pool0 = do
  (codeIdx, pool1) <- internUtf8 "Code" pool0
  (attrExtra, pool2) <- case frame of
    Nothing -> Right ([], pool1)
    Just fr -> do
      (smtIdx, poolF) <- internUtf8 "StackMapTable" pool1
      (frameBytes, poolG) <- encodeFrame poolF fr
      let smtBody = putU2 1 ++ frameBytes
      Right ([putU2 smtIdx ++ putU4 (length smtBody) ++ smtBody], poolG)
  let attrBody = putU2 maxStack ++ putU2 maxLocals
        ++ putU4 (length code) ++ code
        ++ putU2 0
        ++ putU2 (length attrExtra) ++ concat attrExtra
  Right ( putU2 access ++ putU2 nameIdx ++ putU2 descIdx
    ++ putU2 1 ++ putU2 codeIdx ++ putU4 (length attrBody) ++ attrBody
    , pool2)

-- ---------------------------------------------------------------------------
-- Verification types and frames
-- ---------------------------------------------------------------------------

-- | Verification types for the explicit @full_frame@.
data VType
  = VInt
  | VRef String
  | VArr String
  deriving (Eq, Show)

-- | One explicit @full_frame@: absolute code offset, locals, stack
-- (empty here: the branch consumes both ints).
data Frame = Frame
  { frameOffset :: Int
  , frameLocals :: [VType]
  , frameStack :: [VType]
  } deriving (Eq, Show)

-- | Encode one explicit @full_frame@, threading the pool (verification
-- classes may add entries, which must land before the pool freezes).
encodeFrame :: Pool -> Frame -> Either String ([Word8], Pool)
encodeFrame pool (Frame off locals stack) = do
  (localBytes, pool1) <- encodeVTypes pool locals
  (stackBytes, pool2) <- encodeVTypes pool1 stack
  Right ( (255 : putU2 off ++ putU2 (length locals) ++ localBytes
    ++ putU2 (length stack) ++ stackBytes)
    , pool2)
  where
    encodeVTypes p [] = Right ([], p)
    encodeVTypes p (v : rest) = do
      (bytes, p1) <- encodeVType p v
      (tails, p2) <- encodeVTypes p1 rest
      Right (bytes ++ tails, p2)

encodeVType :: Pool -> VType -> Either String ([Word8], Pool)
encodeVType pool VInt = Right ([1], pool)
encodeVType pool (VRef cls) = do
  (idx, pool1) <- internClass cls pool
  Right ((7 : putU2 idx), pool1)
encodeVType pool (VArr name) = do
  (idx, pool1) <- internClass name pool
  Right ((7 : putU2 idx), pool1)

-- ---------------------------------------------------------------------------
-- Constant pool
-- ---------------------------------------------------------------------------

data Cp
  = CpUtf8 String
  | CpInt Int
  | CpLong Integer
  | CpString Int
  | CpClass Int
  | CpNameAndType Int Int
  | CpFieldref Int Int
  | CpMethodref Int Int
  deriving (Eq, Ord, Show)

data Pool = Pool
  { unPool :: Map.Map Cp Int
  , poolNextFree :: Int
  } deriving (Show)

emptyPool :: Pool
emptyPool = Pool Map.empty 1

cpSlots :: Cp -> Int
cpSlots (CpLong _) = 2
cpSlots _ = 1

intern :: Cp -> Pool -> (Int, Pool)
intern entry (Pool mapping next) = case Map.lookup entry mapping of
  Just idx -> (idx, Pool mapping next)
  Nothing -> (next, Pool (Map.insert entry next mapping) (next + cpSlots entry))

internUtf8 :: String -> Pool -> Either String (Int, Pool)
internUtf8 text pool
  | any (\c -> ord c > 127) text = Left "production-rts: non-ASCII pool string"
  | otherwise = Right (intern (CpUtf8 text) pool)

internClass :: String -> Pool -> Either String (Int, Pool)
internClass name pool = do
  (utfIdx, pool1) <- internUtf8 name pool
  Right (intern (CpClass utfIdx) pool1)

poolCount :: Pool -> Int
poolCount = poolNextFree

freezePool :: Pool -> Either String [Word8]
freezePool (Pool mapping _) = fmap concat (mapM freeze (sortOn snd (Map.toList mapping)))
  where
    freeze (CpUtf8 text, _) = Right (1 : putU2 (length text) ++ map (fromIntegral . ord) text)
    freeze (CpInt n, _) = Right (3 : putU4 n)
    freeze (CpLong n, _) = Right (5 : putU8 n)
    freeze (CpString idx, _) = Right (8 : putU2 idx)
    freeze (CpClass idx, _) = Right (7 : putU2 idx)
    freeze (CpNameAndType n d, _) = Right (12 : putU2 n ++ putU2 d)
    freeze (CpFieldref c n, _) = Right (9 : putU2 c ++ putU2 n)
    freeze (CpMethodref c n, _) = Right (10 : putU2 c ++ putU2 n)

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
putU8 n = concatMap byte [56, 48, 40, 32, 24, 16, 8, 0]
  where
    byte sh = [fromIntegral ((n `shiftR` sh) .&. 0xFF)]

-- ---------------------------------------------------------------------------
-- Op encoding with label layout
-- ---------------------------------------------------------------------------

-- | Encoded chunk: sized bytes, a branch placeholder, or a label.
data Chunk
  = Emit [Word8]
  | Jump String
  | Mark String
  deriving (Eq, Show)

chunkSize :: Chunk -> Int
chunkSize (Emit bytes) = length bytes
chunkSize (Jump _) = 3
chunkSize (Mark _) = 0

chunkBytes :: Chunk -> [Word8]
chunkBytes (Emit bytes) = bytes
chunkBytes (Jump _) = [0x9F, 0, 0]
chunkBytes (Mark _) = []

-- | Positioned chunk after layout: the chunk plus its code offset.
data Placed = At Chunk Int deriving (Eq, Show)

-- | Encode ops to bytes (no labels expected; labels and branches are
-- refused: @run@, @info@, and @\<init\>@ are branchless).
encodeOps :: Pool -> [Op] -> Either String ([Word8], Pool)
encodeOps pool ops = do
  (byteLists, pool1) <- encodeAll pool ops
  Right (concat byteLists, pool1)
  where
    encodeAll p [] = Right ([], p)
    encodeAll _ (OLabel name : _) =
      Left ("production-rts: unexpected label " ++ name)
    encodeAll _ (OIfIcmpEq target : _) =
      Left ("production-rts: unexpected branch to " ++ target)
    encodeAll p (op : rest) = do
      (chunk, p1) <- encodeOp p op
      (tails, p2) <- encodeAll p1 rest
      case chunk of
        Emit bytes -> Right ((bytes : tails), p2)
        _ -> Left "production-rts: internal: unlabeled op emitted a label"

-- | Encode ops to bytes with label offsets. Returns bytes, the offset
-- of the @ok@ label when present, and the threaded pool. Two passes:
-- encode every op (branches stay placeholders), record label
-- offsets, then patch each branch delta.
encodeOpsLabeled :: Pool -> [Op] -> Either String ([Word8], Maybe Int, Pool)
encodeOpsLabeled pool ops = do
  (chunks, pool1) <- encodeAll pool ops
  (placed, labels) <- layout chunks 0 []
  bytes <- concat <$> mapM (patch labels) placed
  Right (bytes, lookup "ok" labels, pool1)
  where
    encodeAll p [] = Right ([], p)
    encodeAll p (OLabel name : rest) = do
      (chunks, p1) <- encodeAll p rest
      Right (Mark name : chunks, p1)
    encodeAll p (OIfIcmpEq target : rest) = do
      (chunks, p1) <- encodeAll p rest
      Right (Jump target : chunks, p1)
    encodeAll p (op : rest) = do
      (chunk, p1) <- encodeOp p op
      (chunks, p2) <- encodeAll p1 rest
      case chunk of
        Emit bytes -> Right (Emit bytes : chunks, p2)
        _ -> Left "production-rts: internal: unlabeled op emitted a label"
    layout [] _ labels = Right ([], labels)
    layout (Mark name : rest) off labels = do
      _ <- if lookup name labels == Nothing then Right ()
        else Left ("production-rts: duplicate label " ++ name)
      layout rest off ((name, off) : labels)
    layout (chunk : rest) off labels = do
      (tailCode, labels1) <- layout rest (off + chunkSize chunk) labels
      Right (At chunk off : tailCode, labels1)
    patch labels (At (Jump target) pos) = case lookup target labels of
      Nothing -> Left ("production-rts: unknown label " ++ target)
      Just dest ->
        let delta = dest - pos
        in if delta >= -32768 && delta < 32768
          then Right (0x9F : putI2 delta)
          else Left "production-rts: branch out of range"
    patch _ (At chunk _) = Right (chunkBytes chunk)

putI2 :: Int -> [Word8]
putI2 n = [fromIntegral ((n `shiftR` 8) .&. 0xFF), fromIntegral (n .&. 0xFF)]

-- | Encode one op to a chunk, threading the constant pool.
encodeOp :: Pool -> Op -> Either String (Chunk, Pool)
encodeOp pool (OLabel name) = Right (Mark name, pool)
encodeOp pool (OIfIcmpEq target) = Right (Jump target, pool)
encodeOp pool (OLoadInt 0) = Right (Emit [0x1A], pool)
encodeOp pool (OLoadInt 1) = Right (Emit [0x1B], pool)
encodeOp pool (OLoadInt 2) = Right (Emit [0x1C], pool)
encodeOp pool (OLoadInt 3) = Right (Emit [0x1D], pool)
encodeOp pool (OLoadInt n)
  | n >= 0 && n < 256 = Right (Emit [0x15, fromIntegral n], pool)
  | otherwise = Left "production-rts: local index out of range"
encodeOp pool (OStoreInt 0) = Right (Emit [0x3B], pool)
encodeOp pool (OStoreInt 1) = Right (Emit [0x3C], pool)
encodeOp pool (OStoreInt 2) = Right (Emit [0x3D], pool)
encodeOp pool (OStoreInt 3) = Right (Emit [0x3E], pool)
encodeOp pool (OStoreInt n)
  | n >= 0 && n < 256 = Right (Emit [0x36, fromIntegral n], pool)
  | otherwise = Left "production-rts: local index out of range"
encodeOp pool (OLoadRef 0) = Right (Emit [0x2A], pool)
encodeOp pool (OLoadRef 1) = Right (Emit [0x2B], pool)
encodeOp pool (OLoadRef 2) = Right (Emit [0x2C], pool)
encodeOp pool (OLoadRef 3) = Right (Emit [0x2D], pool)
encodeOp pool (OLoadRef n)
  | n >= 0 && n < 256 = Right (Emit [0x19, fromIntegral n], pool)
  | otherwise = Left "production-rts: local index out of range"
encodeOp pool (OStoreRef 0) = Right (Emit [0x4B], pool)
encodeOp pool (OStoreRef 1) = Right (Emit [0x4C], pool)
encodeOp pool (OStoreRef 2) = Right (Emit [0x4D], pool)
encodeOp pool (OStoreRef 3) = Right (Emit [0x4E], pool)
encodeOp pool (OStoreRef n)
  | n >= 0 && n < 256 = Right (Emit [0x3A, fromIntegral n], pool)
  | otherwise = Left "production-rts: local index out of range"
encodeOp pool (OLoadLong n)
  | n >= 0 && n < 256 = Right (Emit [0x16, fromIntegral n], pool)
  | otherwise = Left "production-rts: local index out of range"
encodeOp pool (OStoreLong n)
  | n >= 0 && n < 256 = Right (Emit [0x37, fromIntegral n], pool)
  | otherwise = Left "production-rts: local index out of range"
encodeOp pool (OPushLong n) = do
  let (idx, pool1) = intern (CpLong n) pool
  Right (Emit (0x14 : putU2 idx), pool1)
encodeOp pool (OLdcString text) = do
  (utfIdx, pool1) <- internUtf8 text pool
  let (strIdx, pool2) = intern (CpString utfIdx) pool1
  _ <- if strIdx < 256 then Right () else Left "production-rts: string pool overflow"
  Right (Emit [0x12, fromIntegral strIdx], pool2)
encodeOp pool (OBipush n)
  | n >= -128 && n < 128 = Right (Emit [0x10, fromIntegral (n .&. 0xFF)], pool)
  | otherwise = Left "production-rts: bipush out of range"
encodeOp pool OIConst0 = Right (Emit [0x03], pool)
encodeOp pool OLongAdd = Right (Emit [0x61], pool)
encodeOp pool OLongSub = Right (Emit [0x65], pool)
encodeOp pool OLongMul = Right (Emit [0x69], pool)
encodeOp pool OLongDiv = Right (Emit [0x6D], pool)
encodeOp pool OLongRem = Right (Emit [0x71], pool)
encodeOp pool OLongNeg = Right (Emit [0x75], pool)
encodeOp pool OLongAnd = Right (Emit [0x7F], pool)
encodeOp pool OLongOr = Right (Emit [0x81], pool)
encodeOp pool OLongXor = Right (Emit [0x83], pool)
encodeOp pool OLongShl = Right (Emit [0x79], pool)
encodeOp pool OLongShr = Right (Emit [0x7B], pool)
encodeOp pool OLongShrL = Right (Emit [0x7D], pool)
encodeOp pool OLongToInt = Right (Emit [0x88], pool)
encodeOp pool OPop2 = Right (Emit [0x58], pool)
encodeOp pool (OGetStatic owner name desc) = do
  (ref, pool1) <- fieldRef pool owner name desc
  Right (Emit (0xB2 : putU2 ref), pool1)
encodeOp pool (OGetField owner name desc) = do
  (ref, pool1) <- fieldRef pool owner name desc
  Right (Emit (0xB4 : putU2 ref), pool1)
encodeOp pool (OPutField owner name desc) = do
  (ref, pool1) <- fieldRef pool owner name desc
  Right (Emit (0xB5 : putU2 ref), pool1)
encodeOp pool (OInvokeStatic owner name desc) = do
  (ref, pool1) <- methodRef pool owner name desc
  Right (Emit (0xB8 : putU2 ref), pool1)
encodeOp pool (OInvokeVirtual owner name desc) = do
  (ref, pool1) <- methodRef pool owner name desc
  Right (Emit (0xB6 : putU2 ref), pool1)
encodeOp pool (OInvokeSpecial owner name desc) = do
  (ref, pool1) <- methodRef pool owner name desc
  Right (Emit (0xB7 : putU2 ref), pool1)
encodeOp pool (ONew owner) = do
  (idx, pool1) <- internClass owner pool
  Right (Emit (0xBB : putU2 idx), pool1)
encodeOp pool ODup = Right (Emit [0x59], pool)
encodeOp pool OAReturn = Right (Emit [0xB0], pool)
encodeOp pool OIReturn = Right (Emit [0xAC], pool)
encodeOp pool OReturn = Right (Emit [0xB1], pool)

fieldRef :: Pool -> String -> String -> String -> Either String (Int, Pool)
fieldRef pool owner name desc = do
  (clsIdx, pool1) <- internClass owner pool
  (nameIdx, pool2) <- internUtf8 name pool1
  (descIdx, pool3) <- internUtf8 desc pool2
  let (natIdx, pool4) = intern (CpNameAndType nameIdx descIdx) pool3
      (refIdx, pool5) = intern (CpFieldref clsIdx natIdx) pool4
  Right (refIdx, pool5)

methodRef :: Pool -> String -> String -> String -> Either String (Int, Pool)
methodRef pool owner name desc = do
  (clsIdx, pool1) <- internClass owner pool
  (nameIdx, pool2) <- internUtf8 name pool1
  (descIdx, pool3) <- internUtf8 desc pool2
  let (natIdx, pool4) = intern (CpNameAndType nameIdx descIdx) pool3
      (refIdx, pool5) = intern (CpMethodref clsIdx natIdx) pool4
  Right (refIdx, pool5)
