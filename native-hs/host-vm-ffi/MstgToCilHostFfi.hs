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
  ) where

import Data.ByteString (ByteString)
import CilAst
import CilDllWriter (writeDllAnyCpuWithExts, writeRuntimeConfig)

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

isCompletedGet :: CallSite
isCompletedGet = CallSite taskRef "get_IsCompleted" True [] TBool []

taskDelay :: CallSite
taskDelay = CallSite taskRef "Delay" False [] (TClass taskRef) [TInt32]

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

-- | C4: async Task<long> bridge — real Task.Delay wait via
-- IsCompleted polling (no blocking Wait/Result in emitted code),
-- Task.FromResult values read through the reflection bridge, exact
-- sum printed.
ck4Main :: CilTypeDef
ck4Main = CilTypeDef ns "Ck4Main" True False False sysObject []
  [ mkMethod "Main" TVoid [] True
      [TObject, TObject, TObject, TInt64]
      [ ILdcI4 200, ICall taskDelay, IStLoc 0
      , ILabel (Label "WLOOP")
      , ILdLoc 0, ICall isCompletedGet
      , IBrTrue (Label "WDONE")
      , IBr (Label "WLOOP")
      , ILabel (Label "WDONE")
      , ILdStr "C4DELAY:done", ICall writeLine
      , ILdcI8 1000000, ICall fromResult, IStLoc 1
      , ILdcI8 2000000, ICall fromResult, IStLoc 2
      , ILdLoc 1, ICall (CallSite (localRef "Ck4Main") "GetResult" False []
          TInt64 [TObject])
      , IStLoc 3
      , ILdLoc 2, ICall (CallSite (localRef "Ck4Main") "GetResult" False []
          TInt64 [TObject])
      , ILdLoc 3, IAdd, IStLoc 3
      , ILdStr "C4:"
      , ILdLocA 3, ICall int64ToString, ICall strConcat2
      , ICall writeLine
      , IRet
      ]
  , mkMethod "GetResult" TInt64 [("task", TObject)] True [TObject, TObject]
      [ ILdArg 0, ICall getTypeOf
      , ILdStr "Result", ICall getProp
      , IStLoc 0
      , ILdLoc 0, ILdArg 0, ILdNull, ICall propGetValue
      , IStLoc 1
      , ILdLoc 1, IUnboxAny TInt64
      , IRet
      ]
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

