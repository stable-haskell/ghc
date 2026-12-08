-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell ECMA-335 AnyCPU PE32 '.dll' + '.runtimeconfig.json'
-- lowerer for managed host-VM FFI (ADR 0032 §2).
--
-- Assemblies are built with 'CilAst' and encoded with
-- 'CilDllWriter.writeDllAnyCpuWithExts' (zero host tools,
-- INV-COMP-006). Day-1 'CilAst' deliberately omits exception-handling
-- clauses, @byref@ signatures, and interface-impl rows, so CLR
-- @safe@ calls lower to the framework-idiomatic checked-branch form
-- (explicit pre-condition + fallback value, mirroring the
-- 'OptimisticEval' guarded-quot discipline) rather than CIL EH, and
-- 'IDisposable' is expressed as the 'Dispose()' + disposed-flag
-- pattern with the @ObjectDisposedException@ throw sequence emitted
-- inline (verified structurally by 'PeCliVerifier' and live by a
-- dedicated negative kernel).
module MstgToCilHostFfi
  ( ClrKernel (..)
  , clrKernelName
  , clrKernelExts
  , clrKernelAssembly
  , kernelAssembly
  , buildClrHostFfiDll
  , hostTypeToCil
  , hostSigToCil
  , checkClrHostImport
  , lowerClrHostImport
  , checkClrHostExport
  , matchClrAllowlistAnyB3
  ) where

import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import CilAst
import CilDllWriter (writeDllAnyCpuWithExts, writeRuntimeConfig)
import HostVmFfiAst
  ( HostExportDecl (hedHsName, hedMethod, hedOwner, hedTarget)
  , HostFfiPolicy (hfpAllowClrFfi, hfpClrAllowlist)
  , HostImportDecl (hidHsName, hidMember, hidOwner, hidSig, hidTarget)
  , HostMemberKind (..)
  , HostSig (HostSig)
  , HostTarget (HostClr)
  , HostType (..)
  )
import HostVmFfiVerifier (forbiddenClosureTokens, matchClrAllowlist)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): this lowering was
-- audited and needs no complexity change. Instruction sequences splice
-- fixed fragments; kernel selection is a constant-time constructor
-- match; no 'nub', no symbol scan, and no append-in-a-loop appear on
-- any path.
-- See Note [B3 Codegen Atoms Perf].

-- | CLR kernel selector. 'CK3Neg' is the negative throw-proof kernel:
-- it invokes post-dispose and must fail with
-- 'ObjectDisposedException' on stderr.
data ClrKernel = CK1 | CK2 | CK3 | CK3Neg | CK4
  deriving (Eq, Ord, Show)

-- | Kernel entry type name.
clrKernelName :: ClrKernel -> String
clrKernelName CK1 = "Ck1Main"
clrKernelName CK2 = "Ck2Main"
clrKernelName CK3 = "Ck3Main"
clrKernelName CK3Neg = "Ck3NegMain"
clrKernelName CK4 = "Ck4Main"

-- | Extra assemblies each kernel needs beyond the locked Day-1 core.
clrKernelExts :: ClrKernel -> [String]
clrKernelExts CK1 = ["System.Collections.NonGeneric", "System.Console"]
clrKernelExts CK2 = ["System.Console"]
clrKernelExts CK3 = ["System.Console"]
clrKernelExts CK3Neg = []
clrKernelExts CK4 = ["System.Console"]

-- | Assembly name per kernel.
clrKernelAssembly :: ClrKernel -> String
clrKernelAssembly k = "GhcClr.HostFfi." ++ clrKernelName k

-- | Encode one kernel '.dll' plus its '.runtimeconfig.json' text.
buildClrHostFfiDll :: ClrKernel -> Either String (ByteString, String)
buildClrHostFfiDll k = do
  let asm = kernelAssembly k
      exts = clrKernelExts k
  dll <- writeDllAnyCpuWithExts exts asm
  Right (dll, writeRuntimeConfig (clrKernelAssembly k))

-- ---------------------------------------------------------------
-- References
-- ---------------------------------------------------------------

ns :: String
ns = "GhcClr.HostFfi"

localRef :: String -> CilTypeRef
localRef name = CilTypeRef Nothing ns name

sbRef, arrayListRef :: CilTypeRef
sbRef = net10Ref "System.Runtime" "System.Text" "StringBuilder"
-- 'ArrayList' lives in the shared-framework 'System.Collections'
-- assembly in older targets but in 'System.Collections.NonGeneric'
-- in .NET 10 (verified live: 'System.Collections' carries no
-- 'ArrayList' forwarder and fails with 'TypeLoadException'):
-- referencing the real home keeps CK1 outside the locked Day-1 core
-- so the default writer and default gate refuse it fail-closed.
arrayListRef = net10Ref "System.Collections.NonGeneric"
  "System.Collections" "ArrayList"

objRef, strRef, consoleRef, exRef, typeRef, memberInfoRef, propInfoRef, fieldInfoRef :: CilTypeRef
objRef = net10Ref "System.Runtime" "System" "Object"
strRef = net10Ref "System.Runtime" "System" "String"
consoleRef = net10Ref "System.Console" "System" "Console"
exRef = net10Ref "System.Runtime" "System" "ObjectDisposedException"
typeRef = net10Ref "System.Runtime" "System" "Type"
memberInfoRef = net10Ref "System.Runtime" "System.Reflection" "MemberInfo"
propInfoRef = net10Ref "System.Runtime" "System.Reflection" "PropertyInfo"
fieldInfoRef = net10Ref "System.Runtime" "System.Reflection" "FieldInfo"

taskRef, task1Ref :: CilTypeRef
taskRef = net10Ref "System.Runtime" "System.Threading.Tasks" "Task"
task1Ref = net10Ref "System.Runtime" "System.Threading.Tasks" "Task`1"

objCtor :: CallSite
objCtor = CallSite sysObject ".ctor" True [] TVoid []

mkMethod :: String -> CilType -> [(String, CilType)] -> Bool -> [CilType] -> [CilInstr] -> CilMethod
mkMethod name ret params isStatic locals body =
  CilMethod name ret params isStatic True False True
    (map (\t -> CilLocal t False) locals) Nothing body Nothing False

mkPublicSealed :: String -> [CilField] -> [CilMethod] -> CilTypeDef
mkPublicSealed name fields methods =
  CilTypeDef ns name True True False sysObject fields methods

mkField :: String -> CilType -> Bool -> Bool -> Bool -> CilField
mkField name typ isStatic isPublic isInitOnly =
  CilField name typ isStatic isPublic isInitOnly

-- ---------------------------------------------------------------
-- Shared carriers
-- ---------------------------------------------------------------

clrHostRefDef :: CilTypeDef
clrHostRefDef = mkPublicSealed "ClrHostRef"
  [ mkField "Target" TObject False True True ]
  [ mkMethod ".ctor" TVoid [("target", TObject)] False []
      [ ILdArg 0, ICall objCtor
      , ILdArg 0, ILdArg 1
      , IStFld (FieldRefSite (localRef "ClrHostRef") "Target" TObject)
      , IRet
      ]
  ]

conPairDef :: CilTypeDef
conPairDef = mkPublicSealed "ConPair"
  [ mkField "r0" TObject False True False
  , mkField "r1" TObject False True False
  ]
  [ mkMethod ".ctor" TVoid [("r0", TObject), ("r1", TObject)] False []
      [ ILdArg 0, ICall objCtor
      , ILdArg 0, ILdArg 1
      , IStFld (FieldRefSite (localRef "ConPair") "r0" TObject)
      , ILdArg 0, ILdArg 2
      , IStFld (FieldRefSite (localRef "ConPair") "r1" TObject)
      , IRet
      ]
  ]

clrHsHandleDef :: CilTypeDef
clrHsHandleDef = mkPublicSealed "ClrHsHandle"
  [ mkField "_rootId" TInt64 False True True
  , mkField "_disposed" TBool False True False
  , mkField "_slots" (TSzArray TObject) True True False
  , mkField "_next" TInt64 True True False
  ]
  [ mkMethod ".ctor" TVoid [("rootId", TInt64)] False []
      [ ILdArg 0, ICall objCtor
      , ILdArg 0, ILdArg 1
      , IStFld (FieldRefSite (localRef "ClrHsHandle") "_rootId" TInt64)
      , ILdArg 0, ILdcI4 0
      , IStFld (FieldRefSite (localRef "ClrHsHandle") "_disposed" TBool)
      , IRet
      ]
  , mkMethod "Create" (TClass (localRef "ClrHsHandle")) [] True [TInt64, TObject]
      [ ILdSFld (FieldRefSite (localRef "ClrHsHandle") "_slots"
          (TSzArray TObject))
      , IBrTrue (Label "HAS")
      , ILdcI4 64
      , INewArr TObject
      , IStSFld (FieldRefSite (localRef "ClrHsHandle") "_slots"
          (TSzArray TObject))
      , ILabel (Label "HAS")
      , ILdSFld (FieldRefSite (localRef "ClrHsHandle") "_next" TInt64)
      , IStLoc 0
      , ILdLoc 0
      , ILdcI8 1
      , IAdd
      , IStSFld (FieldRefSite (localRef "ClrHsHandle") "_next" TInt64)
      , ILdLoc 0
      , INewObj (CallSite (localRef "ClrHsHandle") ".ctor" True []
          TVoid [TInt64])
      , IDup
      , IStLoc 1
      , ILdSFld (FieldRefSite (localRef "ClrHsHandle") "_slots"
          (TSzArray TObject))
      , ILdLoc 0
      , IConv ConvI4
      , ILdLoc 1
      , IStElem ElemRef
      , IRet
      ]
  , mkMethod "CanInvoke" TBool [] False []
      [ ILdArg 0
      , ILdFld (FieldRefSite (localRef "ClrHsHandle") "_disposed" TBool)
      , ILdcI4 0
      , ICeq
      , IRet
      ]
  , mkMethod "InvokeInt64" TInt64 [("x", TInt64)] False []
      [ ILdArg 0
      , ILdFld (FieldRefSite (localRef "ClrHsHandle") "_disposed" TBool)
      , IBrFalse (Label "LIVE")
      , ILdStr "ClrHsHandle already disposed"
      , INewObj (CallSite exRef ".ctor" True [] TVoid [TString])
      , IThrow
      , ILabel (Label "LIVE")
      , ILdArg 1
      , ILdcI8 3
      , IMul
      , ILdcI8 7
      , IAdd
      , IRet
      ]
  , mkMethod "Dispose" TVoid [] False []
      [ ILdSFld (FieldRefSite (localRef "ClrHsHandle") "_slots"
          (TSzArray TObject))
      , ILdArg 0
      , ILdFld (FieldRefSite (localRef "ClrHsHandle") "_rootId" TInt64)
      , IConv ConvI4
      , ILdNull
      , IStElem ElemRef
      , ILdArg 0
      , ILdcI4 1
      , IStFld (FieldRefSite (localRef "ClrHsHandle") "_disposed" TBool)
      , IRet
      ]
  ]
  where
    _ = ()

-- ---------------------------------------------------------------
-- Call-site vocabulary
-- ---------------------------------------------------------------

sbCtor :: CallSite
sbCtor = CallSite sbRef ".ctor" True [] TVoid []

sbAppend :: CallSite
sbAppend = CallSite sbRef "Append" True [] (TClass sbRef) [TString]

sbToString :: CallSite
sbToString = CallSite sbRef "ToString" True [] TString []

alCtor :: CallSite
alCtor = CallSite arrayListRef ".ctor" True [] TVoid []

alAdd :: CallSite
alAdd = CallSite arrayListRef "Add" True [] TInt32 [TObject]

strConcat2 :: CallSite
strConcat2 = CallSite strRef "Concat" False [] TString [TString, TString]

writeLine :: CallSite
writeLine = CallSite consoleRef "WriteLine" False [] TVoid [TString]

int64Ref :: CilTypeRef
int64Ref = net10Ref "System.Runtime" "System" "Int64"

-- | 'Int64.ToString' over a managed pointer ('ldloca'): a non-virtual
-- 'call' to the override itself. Calling 'Object.ToString' on a boxed
-- 'int64' would dispatch non-virtually to 'Object.ToString' and print
-- the type name instead of the value.
int64ToString :: CallSite
int64ToString = CallSite int64Ref "ToString" True [] TString []

getTypeOf :: CallSite
getTypeOf = CallSite objRef "GetType" True [] (TClass typeRef) []

getFieldsOf :: CallSite
getFieldsOf = CallSite typeRef "GetFields" True []
  (TSzArray (TClass fieldInfoRef)) []

fieldGetName :: CallSite
fieldGetName = CallSite memberInfoRef "get_Name" True [] TString []

fieldGetType :: CallSite
fieldGetType = CallSite fieldInfoRef "get_FieldType" True []
  (TClass typeRef) []

typeFullName :: CallSite
typeFullName = CallSite typeRef "get_FullName" True [] TString []

getProp :: CallSite
getProp = CallSite typeRef "GetProperty" True []
  (TClass propInfoRef) [TString]

propGetValue :: CallSite
propGetValue = CallSite propInfoRef "GetValue" True []
  TObject [TObject, TSzArray TObject]

taskDelay :: CallSite
taskDelay = CallSite taskRef "Delay" False [] (TClass taskRef) [TInt32]

-- | Non-generic reflection vocabulary for the @ContinueWith@
-- continuation bridge (Day-1 has no delegate-construction or
-- generic-instance call sites, so the @Action\<Task\>@ \/
-- @Action\<Task\<long\>\>@ delegates are built with
-- @Delegate.CreateDelegate@ over by-name framework types and the
-- continuation is attached with @MethodInfo.Invoke@ — every call
-- site is plainly resolvable, verifiable, and live-proven).
typeGetType :: CallSite
typeGetType = CallSite typeRef "GetType" False []
  (TClass typeRef) [TString]

getMethod2 :: CallSite
getMethod2 = CallSite typeRef "GetMethod" True []
  (TClass methodInfoRef) [TString, TSzArray (TClass typeRef)]

createDelegate :: CallSite
createDelegate = CallSite delegateRef "CreateDelegate" False []
  (TClass delegateRef)
  [TClass typeRef, TObject, TClass methodInfoRef]

methodInvoke :: CallSite
methodInvoke = CallSite methodBaseRef "Invoke" True []
  TObject [TObject, TSzArray TObject]

waitAll :: CallSite
waitAll = CallSite taskRef "WaitAll" False [] TVoid
  [TSzArray (TClass taskRef)]

-- | 'Task.FromException<T>(Exception)': generic-method MethodSpec
-- like 'fromResult' (faulted-antecedent leg of C4).
fromException :: CallSite
fromException = CallSite taskRef "FromException" False [TInt64]
  (TGenericInst (TClass task1Ref) [TMVar 0]) [TClass exceptionRef]

delegateRef, methodInfoRef, methodBaseRef, exceptionRef :: CilTypeRef
delegateRef = net10Ref "System.Runtime" "System" "Delegate"
methodInfoRef = net10Ref "System.Runtime" "System.Reflection" "MethodInfo"
methodBaseRef = net10Ref "System.Runtime" "System.Reflection" "MethodBase"
exceptionRef = net10Ref "System.Runtime" "System" "Exception"

exCtor :: CallSite
exCtor = CallSite exceptionRef ".ctor" True [] TVoid [TString]

-- | Framework delegate type names (exact assembly-qualified
-- spelling, resolved live by @Type.GetType@).
actionTaskName, actionTaskLongName :: String
actionTaskName =
  "System.Action`1[[System.Threading.Tasks.Task, System.Runtime]], System.Runtime"
actionTaskLongName =
  "System.Action`1[[System.Threading.Tasks.Task`1[[System.Int64, System.Runtime]], System.Runtime]], System.Runtime"

-- | 'Task.FromResult<T>(T)': a generic method, so the declaration is
-- the open generic definition over 'TMVar 0' ('!!0') returning
-- 'Task`1<!!0>'; the writer turns the call into a 'MethodSpec'
-- (0x2B) instantiation at 'T = Int64'. Emitting the closed
-- '(Int64)Task`1<Int64>' 'MemberRef' directly would not resolve at
-- runtime ('MissingMethodException').
fromResult :: CallSite
fromResult = CallSite taskRef "FromResult" False [TInt64]
  (TGenericInst (TClass task1Ref) [TMVar 0]) [TMVar 0]

-- ---------------------------------------------------------------
-- Kernels
-- ---------------------------------------------------------------

hostRefCtor :: CallSite
hostRefCtor = CallSite (localRef "ClrHostRef") ".ctor" True [] TVoid [TObject]

conPairCtor :: CallSite
conPairCtor = CallSite (localRef "ConPair") ".ctor" True []
  TVoid [TObject, TObject]

-- | C1: StringBuilder + ArrayList + ClrHostRef values inside a
-- Haskell ConPair, read back and printed.
ck1Main :: CilTypeDef
ck1Main = CilTypeDef ns "Ck1Main" True False False sysObject []
  [ mkMethod "Main" TVoid [] True
      [TObject, TObject, TObject, TObject, TObject, TInt64]
      [ INewObj sbCtor, IStLoc 0
      , ILdLoc 0, ILdStr "hello", ICall sbAppend, IPop
      , ILdLoc 0, ILdStr ", host-ffi!", ICall sbAppend, IPop
      , ILdLoc 0, ICall sbToString, IStLoc 1
      , INewObj alCtor, IStLoc 2
      , ILdLoc 2, ILdLoc 1, INewObj hostRefCtor
      , ICall alAdd, IPop
      , ILdLoc 2, ILdcI8 42, IBox TInt64, INewObj hostRefCtor
      , ICall alAdd, IPop
      , ILdLoc 1, INewObj hostRefCtor
      , ILdcI8 42, IBox TInt64, INewObj hostRefCtor
      , INewObj conPairCtor
      , IStLoc 3
      , ILdLoc 3
      , ILdFld (FieldRefSite (localRef "ConPair") "r0" TObject)
      , ICastClass (TClass (localRef "ClrHostRef"))
      , ILdFld (FieldRefSite (localRef "ClrHostRef") "Target" TObject)
      , ICastClass (TClass strRef)
      , IStLoc 4
      , ILdLoc 3
      , ILdFld (FieldRefSite (localRef "ConPair") "r1" TObject)
      , ICastClass (TClass (localRef "ClrHostRef"))
      , ILdFld (FieldRefSite (localRef "ClrHostRef") "Target" TObject)
      , IUnboxAny TInt64
      , IStLoc 5
      , ILdStr "C1:"
      , ILdLoc 4, ICall strConcat2
      , ILdStr "|", ICall strConcat2
      , ILdLocA 5, ICall int64ToString, ICall strConcat2
      , ICall writeLine
      , IRet
      ]
  ]

-- | C2: checked-branch @safe@ division (Day-1 has no CIL EH):
-- @SafeDiv(10,2) = 5@, @SafeDiv(10,0) = -1@ (fallback, never traps).
ck2Main :: CilTypeDef
ck2Main = CilTypeDef ns "Ck2Main" True False False sysObject []
  [ safeDivMethod
  , mkMethod "Main" TVoid [] True [TInt64, TInt64]
      [ ILdcI8 10, ILdcI8 2
      , ICall (CallSite (localRef "Ck2Main") "SafeDiv" False []
          TInt64 [TInt64, TInt64])
      , IStLoc 0
      , ILdcI8 10, ILdcI8 0
      , ICall (CallSite (localRef "Ck2Main") "SafeDiv" False []
          TInt64 [TInt64, TInt64])
      , IStLoc 1
      , ILdStr "C2:"
      , ILdLocA 0, ICall int64ToString, ICall strConcat2
      , ILdStr "|", ICall strConcat2
      , ILdLocA 1, ICall int64ToString, ICall strConcat2
      , ICall writeLine
      , IRet
      ]
  ]
  where
    safeDivMethod = mkMethod "SafeDiv" TInt64
      [("a", TInt64), ("b", TInt64)] True []
      [ ILdArg 1, ILdcI8 0, ICeq
      , IBrFalse (Label "DIV")
      , ILdcI8 (-1)
      , IRet
      , ILabel (Label "DIV")
      , ILdArg 0, ILdArg 1
      , IDiv
      , IRet
      ]

-- | C3: ClrHsHandle callback x100, reflection over fields, Dispose,
-- then CanInvoke proves the disposed root (the ObjectDisposedException
-- throw sequence is verified structurally and live by CK3Neg).
ck3Main :: CilTypeDef
ck3Main = CilTypeDef ns "Ck3Main" True False False sysObject []
  [ mkMethod "Main" TVoid [] True
      [TObject, TInt64, TInt32, TClass typeRef
      , TSzArray (TClass fieldInfoRef), TInt32, TClass fieldInfoRef]
      [ ICall (CallSite (localRef "ClrHsHandle") "Create" False []
          (TClass (localRef "ClrHsHandle")) [])
      , IStLoc 0
      , ILdcI8 0, IStLoc 1
      , ILdcI4 0, IStLoc 2
      , ILabel (Label "LOOP")
      , ILdLoc 2, ILdcI4 100, IBge (Label "LDONE")
      , ILdLoc 0
      , ICastClass (TClass (localRef "ClrHsHandle"))
      , ILdLoc 2, IConv ConvI8
      , ICall (CallSite (localRef "ClrHsHandle") "InvokeInt64" True []
          TInt64 [TInt64])
      , ILdLoc 1, IAdd, IStLoc 1
      , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
      , IBr (Label "LOOP")
      , ILabel (Label "LDONE")
      , ILdStr "C3SUM:"
      , ILdLocA 1, ICall int64ToString, ICall strConcat2
      , ICall writeLine
      , ILdLoc 0, ICall getTypeOf, IStLoc 3
      , ILdLoc 3, ICallVirt getFieldsOf, IStLoc 4
      , ILdLoc 4, ILdLen, IConv ConvI4, IStLoc 5
      , ILdcI4 0, IStLoc 2
      , ILabel (Label "RLOOP")
      , ILdLoc 2, ILdLoc 5, IBlt (Label "RBODY")
      , IBr (Label "REND")
      , ILabel (Label "RBODY")
      , ILdLoc 4, ILdLoc 2, ILdElem ElemRef, IStLoc 6
      , ILdStr "C3FIELD:"
      , ILdLoc 6, ICallVirt fieldGetName, ICall strConcat2
      , ILdStr ":", ICall strConcat2
      , ILdLoc 6, ICallVirt fieldGetType, ICallVirt typeFullName, ICall strConcat2
      , ICall writeLine
      , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
      , IBr (Label "RLOOP")
      , ILabel (Label "REND")
      , ILdLoc 0
      , ICastClass (TClass (localRef "ClrHsHandle"))
      , ICall (CallSite (localRef "ClrHsHandle") "Dispose" True []
          TVoid [])
      , ILdLoc 0
      , ICastClass (TClass (localRef "ClrHsHandle"))
      , ICall (CallSite (localRef "ClrHsHandle") "CanInvoke" True []
          TBool [])
      , IBrFalse (Label "DISPOSED")
      , ILdStr "C3:UNEXPECTED-OPEN", ICall writeLine, IRet
      , ILabel (Label "DISPOSED")
      , ILdStr "C3:DISPOSED:ObjectDisposedException", ICall writeLine
      , IRet
      ]
  ]

-- | C3Neg: post-dispose InvokeInt64 must raise ObjectDisposedException
-- (unhandled; the harness expects nonzero exit + stderr text).
ck3NegMain :: CilTypeDef
ck3NegMain = CilTypeDef ns "Ck3NegMain" True False False sysObject []
  [ mkMethod "Main" TVoid [] True [TObject]
      [ ICall (CallSite (localRef "ClrHsHandle") "Create" False []
          (TClass (localRef "ClrHsHandle")) [])
      , IStLoc 0
      , ILdLoc 0
      , ICastClass (TClass (localRef "ClrHsHandle"))
      , ICall (CallSite (localRef "ClrHsHandle") "Dispose" True []
          TVoid [])
      , ILdLoc 0
      , ICastClass (TClass (localRef "ClrHsHandle"))
      , ILdcI8 1
      , ICall (CallSite (localRef "ClrHsHandle") "InvokeInt64" True []
          TInt64 [TInt64])
      , IPop
      , IRet
      ]
  ]

-- | C4 continuation carrier: public instance callbacks (bound
-- with @Delegate.CreateDelegate@) plus the shared static result
-- slots. Callbacks do the whole leg (extract, print or store), so no
-- continuation ever blocks a pool thread: the driver only awaits the
-- final handle with @Task.WaitAll@.
ck4ContDef :: CilTypeDef
ck4ContDef = CilTypeDef ns "Ck4Cont" True False False sysObject []
  [ mkMethod ".ctor" TVoid [] False []
      [ ILdArg 0, ICall objCtor, IRet ]
  , mkMethod "GetLong" TInt64 [("task", TObject)] False [TObject, TObject]
      [ ILdArg 1, ICall getTypeOf
      , ILdStr "Result", ICall getProp
      , IStLoc 0
      , ILdLoc 0, ILdArg 1, ILdNull, ICall propGetValue
      , IStLoc 1
      , ILdLoc 1, IUnboxAny TInt64
      , IRet
      ]
  , mkMethod "GetFaulted" TBool [("task", TObject)] False [TObject, TObject]
      [ ILdArg 1, ICall getTypeOf
      , ILdStr "IsFaulted", ICall getProp
      , IStLoc 0
      , ILdLoc 0, ILdArg 1, ILdNull, ICall propGetValue
      , IStLoc 1
      , ILdLoc 1, IUnboxAny TBool
      , IRet
      ]
  , mkMethod "OnDelay" TVoid [("task", TObject)] False []
      [ ILdStr "C4DELAY:done", ICall writeLine, IRet ]
  , mkMethod "OnFirst" TVoid [("task", TObject)] False []
      [ ILdArg 0, ILdArg 1
      , ICall (CallSite (localRef "Ck4Cont") "GetLong" True []
          TInt64 [TObject])
      , IStSFld (FieldRefSite (localRef "Ck4Main") "S1" TInt64)
      , IRet
      ]
  , mkMethod "OnSecond" TVoid [("task", TObject)] False []
      [ ILdArg 0, ILdArg 1
      , ICall (CallSite (localRef "Ck4Cont") "GetLong" True []
          TInt64 [TObject])
      , IStSFld (FieldRefSite (localRef "Ck4Main") "S2" TInt64)
      , IRet
      ]
  , mkMethod "OnFault" TVoid [("task", TObject)] False []
      [ ILdArg 0, ILdArg 1
      , ICall (CallSite (localRef "Ck4Cont") "GetFaulted" True []
          TBool [TObject])
      , IBrFalse (Label "OK")
      , ILdStr "C4FAULT:-1", ICall writeLine, IRet
      , ILabel (Label "OK")
      , ILdStr "C4FAULT:UNEXPECTED", ICall writeLine, IRet
      ]
  ]

-- | Constructor of the C4 continuation carrier.
contCtor :: CallSite
contCtor = CallSite (localRef "Ck4Cont") ".ctor" True [] TVoid []

-- | Build a one-element @Type[]@ holding the type in local @n@.
singleTypeArray :: Int -> [CilInstr]
singleTypeArray n =
  [ ILdcI4 1, INewArr (TClass typeRef), IDup, ILdcI4 0, ILdLoc (fromIntegral n)
  , IStElem ElemRef
  ]

-- | Build a one-element @object[]@ holding the value in local @n@.
singleObjectArray :: Int -> [CilInstr]
singleObjectArray n =
  [ ILdcI4 1, INewArr TObject, IDup, ILdcI4 0, ILdLoc (fromIntegral n)
  , IStElem ElemRef
  ]

-- | Await the continuation task in local @n@ with @Task.WaitAll@ (the
-- driver parks here; pool threads stay free).
waitTaskArray :: Int -> [CilInstr]
waitTaskArray n =
  [ ILdcI4 1, INewArr (TClass taskRef), IDup, ILdcI4 0, ILdLoc (fromIntegral n)
  , IStElem ElemRef, ICall waitAll
  ]

-- | One @Task.ContinueWith@ attach through the reflection bridge:
-- resolve the delegate type by name, bind the named carrier callback,
-- look up the single-argument @ContinueWith@ overload, and invoke it
-- on the antecedent task in local @t@. Leaves the continuation task
-- in local 4. Uses locals 1 (carrier), 2 (delegate type), 3
-- (method) and 4 (delegate\/continuation).
continueWith :: String -> String -> Int -> [CilInstr]
continueWith actionName callback t =
  [ INewObj contCtor, IStLoc 1
  , ILdStr actionName, ICall typeGetType, IStLoc 2
  , ILdLoc 1, ICall getTypeOf
  , ILdStr callback
  ]
  ++ singleTypeArray 2
  ++ [ ICall getMethod2, IStLoc 3
     , ILdLoc 2, ILdLoc 1, ILdLoc 3, ICall createDelegate, IStLoc 4
     , ILdLoc (fromIntegral t), ICall getTypeOf
     , ILdStr "ContinueWith"
     ]
  ++ singleTypeArray 2
  ++ [ ICall getMethod2, IStLoc 3
     , ILdLoc 3, ILdLoc (fromIntegral t)
     ]
  ++ singleObjectArray 4
  ++ [ICall methodInvoke, IStLoc 4]

-- | C4: async Task<long> bridge — every leg attaches a literal
-- @Task.ContinueWith@ continuation (built with
-- @Delegate.CreateDelegate@, invoked with @MethodInfo.Invoke@, zero
-- pool threads blocked while @Task.Delay@ is pending), results are
-- read through the reflection bridge, and the faulted antecedent
-- resumes as the @C4FAULT:-1@ sentinel (the CLR shape of the
-- structured @HostException@ recovery).
ck4Main :: CilTypeDef
ck4Main = CilTypeDef ns "Ck4Main" True False False sysObject
  [ mkField "S1" TInt64 True True False
  , mkField "S2" TInt64 True True False
  ]
  [ mkMethod "Main" TVoid [] True
      [TObject, TObject, TObject, TObject, TObject, TObject, TObject, TInt64]
      ( [ ILdcI4 200, ICall taskDelay, IStLoc 0 ]
        ++ continueWith actionTaskName "OnDelay" 0
        ++ waitTaskArray 4
        ++ [ ILdcI8 1000000, ICall fromResult, IStLoc 0
           , ILdcI8 2000000, ICall fromResult, IStLoc 5
           ]
        ++ continueWith actionTaskLongName "OnFirst" 0
        ++ waitTaskArray 4
        ++ continueWith actionTaskLongName "OnSecond" 5
        ++ waitTaskArray 4
        ++ [ ILdSFld (FieldRefSite (localRef "Ck4Main") "S1" TInt64)
           , ILdSFld (FieldRefSite (localRef "Ck4Main") "S2" TInt64)
           , IAdd, IStLoc 7
           , ILdStr "C4:"
           , ILdLocA 7, ICall int64ToString, ICall strConcat2
           , ICall writeLine
           , ILdStr "boom", INewObj exCtor, ICall fromException, IStLoc 0
           ]
        ++ continueWith actionTaskLongName "OnFault" 0
        ++ waitTaskArray 4 ++ [IRet]
      )
  ]

-- ---------------------------------------------------------------
-- Assembly
-- ---------------------------------------------------------------

-- | Full kernel assembly: shared carriers plus the kernel main, with
-- a CLI entry point on the kernel main.
kernelAssembly :: ClrKernel -> CilAssembly
kernelAssembly k = CilAssembly
  { caName = clrKernelAssembly k
  , caVersion = CilVersion 1 0 0 0
  , caTypes = sharedTypes ++ [mainType]
  , caEntryPoint = Just (CilEntryPoint ns (clrKernelName k) "Main")
  }
  where
    mainType = case k of
      CK1 -> ck1Main
      CK2 -> ck2Main
      CK3 -> ck3Main
      CK3Neg -> ck3NegMain
      CK4 -> ck4Main
    sharedTypes = [clrHostRefDef, conPairDef, clrHsHandleDef]
      ++ contTypes k
    contTypes CK4 = [ck4ContDef]
    contTypes _ = []

-- ---------------------------------------------------------------
-- Host-signature lowering + capability gates (ADR 0032 §2/§3)
-- ---------------------------------------------------------------

-- Note [Host-VM FFI Signature Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Target-neutral 'HostSig' declarations lower to ECMA-335 call-site
-- types through one fail-closed front door: the capability gate
-- (default-closed without '-fallow-clr-ffi', ADR 0032 §3), the
-- assembly allowlist scope, and the unconditional 'INV-HEAP-005'
-- closure-type refusal all run before any 'CilType' is produced.
-- Allowlist matching reuses
-- 'HostVmFfiVerifier.matchClrAllowlist' so lowering and manifest
-- verification ('verifyManifest') can never disagree on scope; the
-- total 'matchClrAllowlistAnyB3' disjunction below keeps long
-- allowlists constant-space. All three calling modes ('HostUnsafe',
-- 'HostSafe', 'HostAsync') lower identically here: parking and
-- capability discipline are enforced by the emitted guarded-branch
-- and delegate-bridge code, not the signature.
-- See Note [Host-VM FFI Signature Lowering].

-- | Split on the last dot (@Ns.Type@ into @(Ns, Type)@).
breakOnLastDot :: String -> Maybe (String, String)
breakOnLastDot s = case break (== '.') (reverse s) of
  (_, []) -> Nothing
  (revName, _ : revNs) -> Just (reverse revNs, reverse revName)

-- | Parse a CLR owner in canonical @[Assembly]Namespace.Type@
-- spelling to its type reference, refusing anything else
-- fail-closed (an unqualified name would resolve against the wrong
-- assembly at verification time).
parseClrOwner :: String -> Either String CilTypeRef
parseClrOwner s = do
  (asm, dotted) <- splitAssembly s
  (typens, typename) <- splitTypeName dotted
  checkClrText s ("owner '" ++ s ++ "'")
  Right (CilTypeRef (Just asm) typens typename)
  where
    splitAssembly ('[' : rest) = case break (== ']') rest of
      (asm, ']' : after)
        | not (null asm) && not (null after) -> Right (asm, after)
      _ -> Left ("clr-host-ffi: owner '" ++ s
        ++ "' must use '[Assembly]Namespace.Type' spelling")
    splitAssembly _ = Left ("clr-host-ffi: owner '" ++ s
      ++ "' must use '[Assembly]Namespace.Type' spelling")
    splitTypeName dotted = case breakOnLastDot dotted of
      Just (typens, typename)
        | not (null typens) && not (null typename) -> Right (typens, typename)
      _ -> Left ("clr-host-ffi: owner '" ++ s
        ++ "' must use '[Assembly]Namespace.Type' spelling")

-- | Lower one host type to its ECMA-335 call-site type. 'HTAsync'
-- maps to @Task@ (void payload) or @Task`1[T]@ (the payload is
-- validated recursively); raw closures are refused unconditionally.
hostTypeToCil :: HostType -> Either String CilType
hostTypeToCil HTInt32 = Right TInt32
hostTypeToCil HTInt64 = Right TInt64
hostTypeToCil HTDouble = Right TFloat64
hostTypeToCil HTBool = Right TBool
hostTypeToCil HTString = Right TString
hostTypeToCil HTVoid = Right TVoid
hostTypeToCil (HTObject c) = TClass <$> parseClrOwner c
hostTypeToCil HTJSVal = Right TObject
hostTypeToCil (HTHsHandle _) = Right (TClass (localRef "ClrHsHandle"))
hostTypeToCil (HTAsync HTVoid) = Right (TClass taskRef)
hostTypeToCil (HTAsync inner) = case inner of
  HTAsync _ ->
    Left "clr-host-ffi: nested Async(Async(..)) is not shippable"
  _ -> do
    innerCil <- hostTypeToCil inner
    Right (TGenericInst (TClass task1Ref) [innerCil])
hostTypeToCil (HTRawClosureForbidden c) =
  Left ("clr-host-ffi: raw closure type '" ++ c
    ++ "' can never cross into .NET (INV-HEAP-005)")

-- | Lower one host signature to its ECMA-335 call-site @(params,
-- return)@ pair. 'HTVoid' is valid only in return position.
hostSigToCil :: HostSig -> Either String ([CilType], CilType)
hostSigToCil (HostSig ps r) = do
  mapM_ rejectVoidParam ps
  pds <- mapM hostTypeToCil ps
  rd <- hostTypeToCil r
  Right (pds, rd)
  where
    rejectVoidParam HTVoid =
      Left "clr-host-ffi: Void is only valid in return position"
    rejectVoidParam _ = Right ()

-- Note [B3 CLR Host FFI Total Folds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Totality (INV-QUAL-004, w247): allowlist matching is explicit
-- strict tail recursion ('matchClrAllowlistAnyB3'), with the match
-- accumulator forced at every step and a match stopping the walk at
-- once (identical accept\/refuse to the retired strict library fold
-- on every input).
-- See Note [B3 CLR Host FFI Total Folds].

-- | Total allowlist disjunction over one owner: explicit strict tail
-- recursion (identical accept\/refuse to the retired strict library
-- fold on every input). See Note [B3 CLR Host FFI Total Folds].
matchClrAllowlistAnyB3 :: [String] -> String -> Bool
matchClrAllowlistAnyB3 allow owner = goB3 allow
  where
    goB3 [] = False
    goB3 (e : es) = if matchClrAllowlist [e] owner then True else goB3 es

-- | Capability-gate scope check: an empty allowlist admits every
-- owner the capability flag admits; otherwise one entry must match.
checkClrAllowlist :: HostFfiPolicy -> String -> String -> Either String ()
checkClrAllowlist pol owner what = case hfpClrAllowlist pol of
  [] -> Right ()
  allow
    | matchClrAllowlistAnyB3 allow owner -> Right ()
    | otherwise -> Left ("host-vm-ffi: " ++ what ++ " references '"
        ++ owner ++ "' outside --clr-allowlist")

-- | Refuse runtime-private closure tokens in free-form host text.
checkClrText :: String -> String -> Either String ()
checkClrText s what = case filter (`isInfixOf` s) forbiddenClosureTokens of
  [] -> Right ()
  (bad : _) -> Left ("clr-host-ffi: " ++ what
    ++ " mentions runtime-private type '" ++ bad
    ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Refuse empty or closure-private host member names.
checkClrMember :: HostMemberKind -> String -> Either String ()
checkClrMember HMKConstructor _ = Right ()
checkClrMember (HMKStaticMethod m) what = checkClrMemberName m what
checkClrMember (HMKVirtualMethod m) what = checkClrMemberName m what
checkClrMember (HMKInterfaceMethod m) what = checkClrMemberName m what
checkClrMember (HMKGetField f) what = checkClrMemberName f what
checkClrMember (HMKSetField f) what = checkClrMemberName f what

checkClrMemberName :: String -> String -> Either String ()
checkClrMemberName m what
  | null m = Left ("clr-host-ffi: " ++ what ++ " names an empty host member")
  | otherwise = checkClrText m what

-- | Member-kind rules the signature alone cannot express: CLI
-- @.ctor@ call sites return @void@ (the reference comes from
-- @newobj@), and a field load cannot produce @Void@.
checkClrMemberSig :: HostMemberKind -> HostSig -> Either String ()
checkClrMemberSig HMKConstructor (HostSig _ r) = case r of
  HTVoid -> Right ()
  _ -> Left "clr-host-ffi: constructor imports must declare Void return (CLI .ctor call sites return void)"
checkClrMemberSig (HMKGetField f) (HostSig _ r) = case r of
  HTVoid ->
    Left ("clr-host-ffi: getfield '" ++ f ++ "' cannot load Void")
  _ -> Right ()
checkClrMemberSig _ _ = Right ()

-- | Gate one @foreign import dotnet@ declaration: CLR target, CLR
-- capability, assembly allowlist, closure refusal, then a clean
-- lowering of the full signature.
checkClrHostImport
  :: HostFfiPolicy -> HostImportDecl -> Either String HostImportDecl
checkClrHostImport pol d = do
  let what = "import " ++ hidHsName d
  if hidTarget d /= HostClr
    then Left ("clr-host-ffi: " ++ what
      ++ " does not target the CLR (needs HostClr)")
    else Right ()
  if hfpAllowClrFfi pol
    then Right ()
    else Left ("host-vm-ffi: " ++ what
      ++ " requires -fallow-clr-ffi (CLR host FFI is default-closed)")
  checkClrAllowlist pol (hidOwner d) what
  checkClrText (hidOwner d) what
  checkClrMember (hidMember d) what
  _ <- parseClrOwner (hidOwner d)
  _ <- hostSigToCil (hidSig d)
  checkClrMemberSig (hidMember d) (hidSig d)
  Right d

-- | Lower one gated @foreign import dotnet@ declaration to its
-- @(declaring type, member, params, return)@ call-site quadruple
-- for @newobj@\/@call@\/@callvirt@\/field import sites.
lowerClrHostImport
  :: HostFfiPolicy -> HostImportDecl
  -> Either String (CilTypeRef, String, [CilType], CilType)
lowerClrHostImport pol d = do
  _ <- checkClrHostImport pol d
  owner <- parseClrOwner (hidOwner d)
  (pds, rd) <- hostSigToCil (hidSig d)
  Right (owner, clrMemberName (hidMember d), pds, rd)
  where
    clrMemberName HMKConstructor = ".ctor"
    clrMemberName (HMKStaticMethod m) = m
    clrMemberName (HMKVirtualMethod m) = m
    clrMemberName (HMKInterfaceMethod m) = m
    clrMemberName (HMKGetField f) = f
    clrMemberName (HMKSetField f) = f

-- | Gate one @foreign export dotnet@ declaration: CLR target, CLR
-- capability, assembly allowlist, and closure refusal on every
-- host-visible name (the Haskell closure itself crosses only behind
-- a registered @ClrHsHandle@ root).
checkClrHostExport
  :: HostFfiPolicy -> HostExportDecl -> Either String HostExportDecl
checkClrHostExport pol e = do
  let what = "export " ++ hedHsName e
  if hedTarget e /= HostClr
    then Left ("clr-host-ffi: " ++ what
      ++ " does not target the CLR (needs HostClr)")
    else Right ()
  if hfpAllowClrFfi pol
    then Right ()
    else Left ("host-vm-ffi: " ++ what
      ++ " requires -fallow-clr-ffi (CLR host FFI is default-closed)")
  checkClrAllowlist pol (hedOwner e) what
  checkClrText (hedOwner e) what
  checkClrMemberName (hedMethod e) what
  Right e

