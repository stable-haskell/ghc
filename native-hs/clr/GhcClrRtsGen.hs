-- SPDX-License-Identifier: Apache-2.0
-- | Day-1 minimal managed runtime model (@GhcClr.Rts@) as CIL type definitions.
--
-- This module is the dual of the C# @GhcClr.Rts.dll@ core for Phase 1:
-- it models the Day-1 runtime shape (plan sections 4.1-4.2) exactly as
-- far as 'CilDllWriter' needs for verifiable kernel assemblies:
-- 'Closure', flat sealed @Con@ carriers, the single-word 'Thunk' state
-- machine, the 'Pap' switch-dispatch carrier, the explicit-stack
-- 'Fiber', the 'Dispatcher' scheduler stub, the 'Capability' fuel
-- carrier, and the dedicated 'BounceException' depth-bounce signal.
--
-- Flag discipline follows the plan and ECMA-335:
--
-- * Ordinary @ConR2.r1@ is @initonly@: the CLR (unlike the JVM) gives
--   no release-store guarantee for @initonly@ primitive/object fields
--   at constructor return on ARM64, so publication of settled payloads
--   always goes through @Volatile.Write@ (see 'Thunk.Publish').
-- * @ConTmcR2.r1@ is deliberately NOT @initonly@: ECMA-335
--   III.1.8.1.2.2 (@ldflda@) makes @ilverify@ reject interior-pointer
--   mutation of an @initonly@ field outside @.ctor@, so strict
--   tail-modulo-cons spine loops need one dedicated mutable tail cell
--   while every other @Con@ payload stays deeply immutable.
-- * Only the RTS-internal 'Thunk' holder uses a @.cctor@ (to install
--   the @UNEVAL@ sentinel); generated guest code never emits one, per
--   @INV-RTS-003@ (CLR type-init failure is sticky and would break CAF
--   retry).
-- * Every @.ctor@ calls the base @.ctor@ first and every method ends
--   with @ret@; @metMaxStack@ is left unset so the writer computes it.
module GhcClrRtsGen
  ( rtsAssemblyName
  , rtsTypeDefs
  , rtsTypeNamesB8
  , rtsTypeIndexB8
  , lookupRtsTypeB8
  , countRtsMethodsB8
  , countRtsInstrsB8
  , rtsCensusB3
  , countRtsMethodsB3
  , countRtsInstrsB3
  ) where

import Data.List (sort)

import qualified Data.Map.Strict as Map
import Data.Word (Word32)

import CilAst
  ( CallSite (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , ConvKind (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , IndKind (..)
  , mscorlibRef
  , net10Ref
  , sysInterlocked
  , sysObject
  , sysValueType
  , sysVolatile
  )

-- | The Day-1 runtime assembly identity. This is both the assembly
-- name used when these definitions are emitted standalone and the
-- namespace of every runtime type below.
rtsAssemblyName :: String
rtsAssemblyName = "GhcClr.Rts"

-- | The Day-1 managed runtime as CIL type definitions, in
-- deterministic emission order. Every class extends @System.Object@
-- (value semantics via @System.ValueType@ are not needed on Day 1).
--
-- Day-2 additions (@ConData@, @ValueTuple2@, @GhcByteArray@,
-- @GhcMutVar@, @GhcMVar@) follow the same
-- discipline: plain verifiable CIL over @object@\/@int64@\/@float64@
-- fields and @object[]@ backing, no managed pointers, no @.cctor@ in
-- guest-visible types. @ByteArray#@ and @MutableByteArray#@ share one
-- runtime type (mutability is a static STG discipline; freezing copies
-- the elements, so a frozen array never observes a later mutation).
--
-- The @Vt2*@ family (see Note [Value-tuple structs]) extends
-- @System.ValueType@ instead: unboxed pairs lower onto these
-- stack-allocated carriers, so hot pair construction and projection
-- allocate no GC heap.
rtsTypeDefs :: [CilTypeDef]
rtsTypeDefs =
  [ closureDef
  , conW1Def
  , conR2Def
  , conTmcR2Def
  , thunkDef
  , papDef
  , fiberDef
  , dispatcherDef
  , capabilityDef
  , bounceExceptionDef
  , nativeStubExceptionDef
  , conDataDef
  , valueTuple2Def
  , vt2IIDef
  , vt2IFDef
  , vt2IODef
  , vt2FIDef
  , vt2FFDef
  , vt2FODef
  , vt2OIDef
  , vt2OFDef
  , vt2OODef
  , ghcByteArrayDef
  , ghcMutVarDef
  , ghcMVarDef
  , ghcArrayDef
  , ghcTVarDef
  , stmTxnDef
  , ghcBigNatDef
  , ghcAddrDef
  , hsExnDef
  , hsWeakDef
  , hsGcHandleDef
  , hsStablePtrDef
  , hsThreadDef
  , catchFrameDef
  , maskFrameDef
  , updateFrameDef
  ]

-- ------------------------------------------------------------ helpers

-- | Local reference to a runtime type defined in this assembly.
rtsRef :: String -> CilTypeRef
rtsRef name = CilTypeRef Nothing rtsAssemblyName name

-- | @[mscorlib]System.Exception@ (framework base for 'BounceException').
sysException :: CilTypeRef
sysException = mscorlibRef "System" "Exception"

-- | @[mscorlib]System.Threading.Monitor@ (blocking 'GhcMVar' takes).
sysMonitorRef :: CilTypeRef
sysMonitorRef = mscorlibRef "System.Threading" "Monitor"

-- | @Monitor.Enter(object)@: static, void.
monitorEnterSite :: CallSite
monitorEnterSite = CallSite sysMonitorRef "Enter" False [] TVoid [TObject]

-- | @Monitor.Exit(object)@: static, void.
monitorExitSite :: CallSite
monitorExitSite = CallSite sysMonitorRef "Exit" False [] TVoid [TObject]

-- | @Monitor.Wait(object)@: static, bool (releases and reacquires).
monitorWaitSite :: CallSite
monitorWaitSite = CallSite sysMonitorRef "Wait" False [] TBool [TObject]

-- | @Monitor.PulseAll(object)@: static, void.
monitorPulseAllSite :: CallSite
monitorPulseAllSite = CallSite sysMonitorRef "PulseAll" False [] TVoid [TObject]

-- | Instance @.ctor@ call site for @System.Object@ (shared by the
-- 'ICall' base-constructor call and the 'INewObj' sentinel build).
objCtorSite :: CallSite
objCtorSite = CallSite (mscorlibRef "System" "Object") ".ctor" True [] TVoid []

-- | Instance @.ctor@ call site for @System.Exception@.
exnCtorSite :: CallSite
exnCtorSite = CallSite sysException ".ctor" True [] TVoid []

-- | @ldarg.0; call System.Object::.ctor@ base-constructor prologue.
baseCtorCall :: [CilInstr]
baseCtorCall = [ILdArg 0, ICall objCtorSite]

-- | Build a public non-virtual method with @initlocals@ and no
-- @maxstack@ pin (the writer computes the depth itself).
mkMethod :: String -> CilType -> [(String, CilType)] -> Bool -> [CilInstr] -> CilMethod
mkMethod name ret params isStatic body =
  CilMethod name ret params isStatic True False True [] Nothing body Nothing False

-- | Build a sealed (or abstract) public class extending
-- @System.Object@ with no fields beyond those given.
mkClass :: String -> Bool -> Bool -> [CilField] -> [CilMethod] -> CilTypeDef
mkClass name sealed abstract fields methods =
  CilTypeDef rtsAssemblyName name True sealed abstract sysObject fields methods

-- | Build a sealed public value type extending @System.ValueType@
-- with no fields beyond those given (see Note [Value-tuple structs]).
mkStruct :: String -> [CilField] -> [CilMethod] -> CilTypeDef
mkStruct name fields methods =
  CilTypeDef rtsAssemblyName name True True False sysValueType fields methods

-- ------------------------------------------------------------ Closure

-- | Abstract empty base of every heap closure (16B header on 64-bit
-- CoreCLR). Carries no fields; identity only.
closureDef :: CilTypeDef
closureDef = mkClass "Closure" False True [] [mkMethod ".ctor" TVoid [] False
  (baseCtorCall ++ [IRet])]

-- --------------------------------------------------------------- Cons

conW1Ref :: CilTypeRef
conW1Ref = rtsRef "ConW1"

conW1W0 :: FieldRefSite
conW1W0 = FieldRefSite conW1Ref "w0" TInt64

-- | Sealed single-@int64@ constructor carrier. @w0@ is a plain field
-- (not @initonly@): Day-1 loop workers may update the lane in place,
-- so immutability is not promised here.
conW1Def :: CilTypeDef
conW1Def = mkClass "ConW1" True False
  [CilField "w0" TInt64 False True False]
  [ mkMethod ".ctor" TVoid [("w", TInt64)] False
      (baseCtorCall ++ [ILdArg 0, ILdArg 1, IStFld conW1W0, IRet])
  , mkMethod "GetW0" TInt64 [] False [ILdArg 0, ILdFld conW1W0, IRet]
  ]

conR2Ref :: CilTypeRef
conR2Ref = rtsRef "ConR2"

conR2R0 :: FieldRefSite
conR2R0 = FieldRefSite conR2Ref "r0" TObject

conR2R1 :: FieldRefSite
conR2R1 = FieldRefSite conR2Ref "r1" TObject

-- | Sealed two-pointer constructor carrier. Both payload fields are
-- @initonly@ (set once in @.ctor@): settled payloads are published
-- to other capabilities via @Volatile.Write@, never by mutating a
-- 'ConR2' in place.
conR2Def :: CilTypeDef
conR2Def = mkClass "ConR2" True False
  [ CilField "r0" TObject False True True
  , CilField "r1" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid [("r0", TObject), ("r1", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld conR2R0
        , ILdArg 0, ILdArg 2, IStFld conR2R1
        , IRet
        ])
  , mkMethod "GetR0" TObject [] False [ILdArg 0, ILdFld conR2R0, IRet]
  , mkMethod "GetR1" TObject [] False [ILdArg 0, ILdFld conR2R1, IRet]
  ]

conTmcR2Ref :: CilTypeRef
conTmcR2Ref = rtsRef "ConTmcR2"

conTmcR2R0 :: FieldRefSite
conTmcR2R0 = FieldRefSite conTmcR2Ref "r0" TObject

conTmcR2R1 :: FieldRefSite
conTmcR2R1 = FieldRefSite conTmcR2Ref "r1" TObject

-- | Dedicated mutable tail cell for strict tail-modulo-constructor
-- spine loops. Same shape as 'ConR2', but @r1@ is deliberately NOT
-- @initonly@: ECMA-335 III.1.8.1.2.2 (@ldflda@) requires
-- @ilverify@ to reject @ldflda@-then-@stind@ mutation of an
-- @initonly@ field outside @.ctor@, so destination-passing TMC loops
-- drive @ref object@ updates through this one GC-tracked mutable
-- slot while ordinary 'ConR2' payloads stay deeply immutable.
conTmcR2Def :: CilTypeDef
conTmcR2Def = mkClass "ConTmcR2" True False
  [ CilField "r0" TObject False True True
  , CilField "r1" TObject False True False
  ]
  [ mkMethod ".ctor" TVoid [("r0", TObject), ("r1", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld conTmcR2R0
        , ILdArg 0, ILdArg 2, IStFld conTmcR2R1
        , IRet
        ])
  , mkMethod "GetR0" TObject [] False [ILdArg 0, ILdFld conTmcR2R0, IRet]
  , mkMethod "GetR1" TObject [] False [ILdArg 0, ILdFld conTmcR2R1, IRet]
  , mkMethod "UpdateTail" TVoid [("value", TObject)] False
      [ ILdArg 0, ILdFldA conTmcR2R1, ILdArg 1
      , IVolatile (IStInd IndRef), IRet ]
  -- | Oracle-safe tail store: plain @volatile. stfld@ (release) with no
  -- managed pointer, so the differential oracle executes the TMC freeze
  -- path while real CoreCLR gets the ARM64 release barrier.
  , mkMethod "SetTail" TVoid [("value", TObject)] False
      [ ILdArg 0, ILdArg 1, IVolatile (IStFld conTmcR2R1), IRet ]
  -- | Acquire-load of the mutable tail cell (ARM64 @ldar@; @volatile.@
  -- prefix, executed by the oracle as a plain load).
  , mkMethod "GetR1Vol" TObject [] False
      [ ILdArg 0, IVolatile (ILdFld conTmcR2R1), IRet ]
  ]

-- -------------------------------------------------------------- Thunk

thunkRef :: CilTypeRef
thunkRef = rtsRef "Thunk"

thunkState :: FieldRefSite
thunkState = FieldRefSite thunkRef "_stateOrPayload" TObject

thunkUneval :: FieldRefSite
thunkUneval = FieldRefSite thunkRef "UNEVAL" TObject

-- | @Interlocked.CompareExchange<object>@ claiming site: the winner
-- installs its fiber as the entry owner, losers spin or block. The
-- location is a managed pointer (@ref@); a by-value first parameter
-- would die at runtime with @MissingMethodException@ like the
-- @Volatile@ sites below.
thunkCasSite :: CallSite
thunkCasSite = CallSite sysInterlocked "CompareExchange" False
  [TObject] (TMVar 0) [TByRef (TMVar 0), TMVar 0, TMVar 0]

-- | @Volatile.Read<object>@ snapshot site: acquire-load of the
-- single-word state machine (ARM64 @ldar@ under the hood). The
-- location is a managed pointer (@ref@); a by-value @(object)@
-- declaration would die at runtime with @MissingMethodException@
-- like the @Write@ site below.
thunkReadSite :: CallSite
thunkReadSite = CallSite sysVolatile "Read" False [TObject] (TMVar 0) [TByRef (TMVar 0)]

-- | @Volatile.Write<object>@ publish site: release-store of the
-- settled WHNF value (ARM64 @stlr@), so no capability ever observes
-- a half-initialized payload. The location parameter is a managed
-- pointer (@ref@): CoreCLR resolves the MemberRef by exact
-- signature, and a by-value @(object, object)@ declaration dies at
-- runtime with @MissingMethodException@ (observed live on
-- tier1/fib under .NET 10 once images passed verification). The
-- declaration is the open generic definition over 'TMVar 0' (like
-- 'fromResult'); the writer instantiates it at @T = object@ via
-- 'MethodSpec'.
thunkWriteSite :: CallSite
thunkWriteSite = CallSite sysVolatile "Write" False
  [TObject] TVoid [TByRef (TMVar 0), TMVar 0]

-- | Single-word thunk state machine. @_stateOrPayload@ starts as the
-- @UNEVAL@ sentinel, transitions to the claiming fiber via
-- @Interlocked.CompareExchange@, and settles to WHNF published with
-- @Volatile.Write@. The @static readonly UNEVAL@ holder is installed
-- in @.cctor@ (RTS-internal immutable holder classes are the one
-- place @.cctor@ is allowed; guest code never emits one).
thunkDef :: CilTypeDef
thunkDef = mkClass "Thunk" True False
  [ CilField "_stateOrPayload" TObject False True False
  , CilField "UNEVAL" TObject True True True
  ]
  [ mkMethod ".cctor" TVoid [] True
      [INewObj objCtorSite, IStSFld thunkUneval, IRet]
  , mkMethod ".ctor" TVoid [] False
      (baseCtorCall ++ [ILdArg 0, ILdSFld thunkUneval, IStFld thunkState, IRet])
  , mkMethod "Evaluate" TObject [] False
      -- Bare calls: the acquire\/release semantics inhere in
      -- @Volatile.Read@\/@Write@ themselves. ECMA-335 III.2.1 only
      -- allows @volatile.@ on memory-access instructions, never on
      -- @call@ (and 0x13 also decodes as @stloc.s@), so no prefix
      -- is emitted here.
      [ ILdArg 0, ILdFldA thunkState
      , ICall thunkReadSite
      , ILdSFld thunkUneval
      , ICeq
      , IBrFalse (Label "eval$done")
      , ILdArg 0, ILdFldA thunkState
      , ILdArg 0, ILdFld thunkState
      , ILdNull
      , ICall thunkCasSite
      , IPop
      , ILabel (Label "eval$done")
      , ILdArg 0, ILdFld thunkState
      , IRet
      ]
  , mkMethod "Publish" TVoid [("value", TObject)] False
      [ ILdArg 0, ILdFldA thunkState, ILdArg 1
      , ICall thunkWriteSite
      , IRet
      ]
  -- | Enter the @BLACKHOLE@: the claiming fiber installs its own
  -- freshly allocated marker (no static sentinel is read, so the
  -- oracle — which never runs @.cctor@ — and real CoreCLR agree).
  -- Release-store, so the claim is visible to every capability.
  , mkMethod "EnterBlackhole" TVoid [("marker", TObject)] False
      [ ILdArg 0, ILdArg 1, IVolatile (IStFld thunkState), IRet ]
  -- | Revert a @BLACKHOLE@ to the original @UNEVAL@ sentinel after a
  -- synchronous @raise#@ or an asynchronous @throwTo@ unwinds through
  -- the claiming @UpdateFrame@ (@INV-RTS-002@, @INV-STACK-001..002@).
  -- A second force re-evaluates cleanly instead of deadlocking.
  , mkMethod "RevertBlackhole" TVoid [] False
      [ ILdArg 0, ILdSFld thunkUneval
      , IVolatile (IStFld thunkState), IRet ]
  -- | Acquire-load of the state word for the blackhole protocol.
  , mkMethod "StateOf" TObject [] False
      [ ILdArg 0, IVolatile (ILdFld thunkState), IRet ]
  -- | Reference-identity test against the claim marker.
  , mkMethod "IsBlackhole" TInt32 [("marker", TObject)] False
      [ ILdArg 0, IVolatile (ILdFld thunkState), ILdArg 1, ICeq
      , IRet
      ]
  ]

-- ---------------------------------------------------------------- Pap

papRef :: CilTypeRef
papRef = rtsRef "Pap"

papCodeSite :: FieldRefSite
papCodeSite = FieldRefSite papRef "code" TInt32

papArgsSite :: FieldRefSite
papArgsSite = FieldRefSite papRef "args" (TSzArray TObject)

-- | Per-assembly Pap application entry shape (emitted by the lowerer
-- into each code class, not by the RTS): @PapApplyK(pap, x0..xK-1)@
-- switches on @Pap.code@ and calls the target with the captured
-- arguments plus the @K@ extras, boxing scalar results to @object@.
-- (The single definition lives in 'JstgToCil'.)

-- | Defunctionalized partial-application carrier (Phase 2B). @code@
-- is a per-assembly function token assigned by the lowerer's Pap
-- pre-pass (one code per same-module target plus one per external
-- token); @args@ holds the captured arguments in order as an
-- @object[]@, so under-application of any arity (the corpus needs up
-- to 6 missing arguments against 64-parameter functions) shares one
-- shape. Application is dispatched by per-assembly @PapApplyK@
-- methods the lowerer emits into the code class (a @switch@ over the
-- codes in scope for that assembly); cross-module codes fall into
-- the default arm (documented: defunctionalization is
-- per-assembly). Both lanes are plain fields; the code is fixed at
-- construction while @args@ is freshly allocated per Pap.
papDef :: CilTypeDef
papDef = mkClass "Pap" True False
  [ CilField "code" TInt32 False True False
  , CilField "args" (TSzArray TObject) False True False
  ]
  [ mkMethod ".ctor" TVoid
      [("code", TInt32), ("args", TSzArray TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IVolatile (IStFld papCodeSite)
        , ILdArg 0, ILdArg 2, IStFld papArgsSite
        , IRet
        ])
  , mkMethod "CodeOf" TInt32 [] False
      [ ILdArg 0, IVolatile (ILdFld papCodeSite), IRet ]
  , mkMethod "ArgsOf" (TSzArray TObject) [] False
      [ ILdArg 0, ILdFld papArgsSite, IRet ]
  ]

-- -------------------------------------------------------------- Fiber

fiberRef :: CilTypeRef
fiberRef = rtsRef "Fiber"

fiberWs :: FieldRefSite
fiberWs = FieldRefSite fiberRef "ws" (TSzArray TObject)

fiberRs :: FieldRefSite
fiberRs = FieldRefSite fiberRef "rs" (TSzArray TObject)

fiberSp :: FieldRefSite
fiberSp = FieldRefSite fiberRef "sp" TInt32

-- | Haskell execution fiber: the explicit Haskell stack lives in
-- @ws@/@rs@ object arrays with @sp@ as the stack pointer
-- (@INV-STACK-001..003@: the Java/CIL stack is never load-bearing).
-- @Push@/@Pop@ are bounds-checked by the future dispatcher; @Fault@
-- raises a managed fault instead of ever overflowing the CIL stack.
fiberDef :: CilTypeDef
fiberDef = mkClass "Fiber" True False
  [ CilField "ws" (TSzArray TObject) False True False
  , CilField "rs" (TSzArray TObject) False True False
  , CilField "sp" TInt32 False True False
  ]
  [ mkMethod ".ctor" TVoid [("capacity", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, INewArr TObject, IStFld fiberWs
        , ILdArg 0, ILdArg 1, INewArr TObject, IStFld fiberRs
        , ILdArg 0, ILdcI4 0, IStFld fiberSp
        , IRet
        ])
  , mkMethod "Push" TVoid [("value", TObject)] False
      [ ILdArg 0, ILdFld fiberWs
      , ILdArg 0, ILdFld fiberSp
      , ILdArg 1
      , IStElem ElemRef
      , ILdArg 0, ILdArg 0, ILdFld fiberSp, ILdcI4 1, IAdd, IStFld fiberSp
      , IRet
      ]
  , mkMethod "Pop" TObject [] False
      [ ILdArg 0, ILdArg 0, ILdFld fiberSp, ILdcI4 1, ISub
      , IDup, IStFld fiberSp, IPop
      , ILdArg 0, ILdFld fiberWs
      , ILdArg 0, ILdFld fiberSp
      , ILdElem ElemRef
      , IRet
      ]
  , mkMethod "Fault" TVoid [] False [INewObj exnCtorSite, IThrow]
  ]

-- --------------------------------------------------------- Dispatcher

-- | Scheduler stub. Day-1 @RunLoop@ is a poll-point skeleton (the
-- real scheduler arrives with capabilities and async delivery); the
-- depth-bounce contract it will serve is documented in 'JstgToCil':
-- guarded methods throw 'BounceException' instead of growing CIL
-- frames past 'JstgToCil.maxClrDirectDepth'.
dispatcherDef :: CilTypeDef
dispatcherDef = mkClass "Dispatcher" True True []
  [ mkMethod "RunLoop" TVoid [("haskellFiber", TClass fiberRef)] True
      [ILabel (Label "run$poll"), IBr (Label "run$poll")]
  ]

-- --------------------------------------------------------- Capability

capabilityFuel :: FieldRefSite
capabilityFuel = FieldRefSite (rtsRef "Capability") "Fuel" TInt32

-- | Capability fuel carrier: @Spend@ decrements the quantum the
-- depth guard consults before entering another direct frame.
capabilityDef :: CilTypeDef
capabilityDef = mkClass "Capability" True False
  [CilField "Fuel" TInt32 False True False]
  [ mkMethod ".ctor" TVoid [("fuel", TInt32)] False
      (baseCtorCall ++ [ILdArg 0, ILdArg 1, IStFld capabilityFuel, IRet])
  , mkMethod "Spend" TVoid [] False
      [ ILdArg 0, ILdArg 0, ILdFld capabilityFuel, ILdcI4 1, ISub
      , IStFld capabilityFuel
      , IRet
      ]
  ]

-- --------------------------------------------------- BounceException

-- | Dedicated depth-bounce signal: guarded @$clrDirect@/@$fiber@
-- frames throw this instead of recursing past the depth budget, so
-- CIL evaluation depth provably never exceeds the bound between
-- bounces (and no 'StackOverflowException' can ever surface).
bounceExceptionDef :: CilTypeDef
bounceExceptionDef = CilTypeDef
  { tdNamespace = rtsAssemblyName
  , tdName = "BounceException"
  , tdPublic = True
  , tdSealed = True
  , tdAbstract = False
  , tdExtends = sysException
  , tdFields = []
  , tdMethods = [mkMethod ".ctor" TVoid [] False
      [ILdArg 0, ICall exnCtorSite, IRet]]
  }

-- ----------------------------------------------------------- ConData

conDataRef :: CilTypeRef
conDataRef = rtsRef "ConData"

conDataTag :: FieldRefSite
conDataTag = FieldRefSite conDataRef "tag" TInt32

conDataRest :: FieldRefSite
conDataRest = FieldRefSite conDataRef "rest" (TSzArray TObject)

-- | Loud failure for native-implemented RTS methods. Every method
-- the differential oracle implements natively (@BigNat*@, @Stm*@)
-- carries a verifiable body that throws this instead, so accidental
-- execution outside the oracle fails loudly rather than silently
-- computing a wrong answer (and @ilverify@ still accepts the body).
nativeStubExceptionDef :: CilTypeDef
nativeStubExceptionDef = CilTypeDef
  { tdNamespace = rtsAssemblyName
  , tdName = "NativeStubException"
  , tdPublic = True
  , tdSealed = True
  , tdAbstract = False
  , tdExtends = sysException
  , tdFields = []
  , tdMethods = [mkMethod ".ctor" TVoid [] False
      [ILdArg 0, ICall exnCtorSite, IRet]]
  }

-- | Throw the native-stub sentinel (method bodies below are replaced
-- by 'CilSimOracle.nativeRtsCall' under interpretation).
nativeThrow :: [CilInstr]
nativeThrow = [INewObj nativeStubCtor, IThrow]
  where
    nativeStubCtor = CallSite (rtsRef "NativeStubException") ".ctor"
      True [] TVoid []

-- | General algebraic constructor carrier: a GHC info-table tag plus
-- mixed payload lanes (three @int64@, one @float64@, eight @object@).
-- The JSTG constructor table (@field_reps@) decides the lane
-- assignment in field order (integer-like reps fill @x0@..@x2@,
-- @float@\/@double@ fills @d0@, lifted\/boxed\/unlifted\/addr fill
-- @r0@..@r7@); further fields spill in field order as boxed values
-- into @rest@ (Phase 2B: class dictionaries through @C:Floating@,
-- 23-to-35-lane tuples and @HasCallStack@ @SrcLoc@ records all
-- lower). Eight object lanes cover class-dictionary constructors
-- through @Ord@ (eight lifted methods). Only @tag@ is @initonly@;
-- payload lanes are plain fields so the verifier accepts
-- constructor-time stores without interior-pointer machinery. The
-- tag-only constructor-time stores are the memory-model negative
-- control: no @volatile.@ prefix is emitted in @.ctor@ bodies.
conDataDef :: CilTypeDef
conDataDef = mkClass "ConData" True False
  [ CilField "tag" TInt32 False True True
  , CilField "x0" TInt64 False True False
  , CilField "x1" TInt64 False True False
  , CilField "x2" TInt64 False True False
  , CilField "d0" TFloat64 False True False
  , CilField "r0" TObject False True False
  , CilField "r1" TObject False True False
  , CilField "r2" TObject False True False
  , CilField "r3" TObject False True False
  , CilField "r4" TObject False True False
  , CilField "r5" TObject False True False
  , CilField "r6" TObject False True False
  , CilField "r7" TObject False True False
  , CilField "rest" (TSzArray TObject) False True False
  ]
  [ mkMethod ".ctor" TVoid
      [ ("tag", TInt32), ("x0", TInt64), ("x1", TInt64)
      , ("x2", TInt64), ("d0", TFloat64)
      , ("r0", TObject), ("r1", TObject), ("r2", TObject)
      , ("r3", TObject), ("r4", TObject), ("r5", TObject)
      , ("r6", TObject), ("r7", TObject)
      , ("rest", TSzArray TObject)
      ] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld conDataTag
        , ILdArg 0, ILdArg 2, IStFld (FieldRefSite conDataRef "x0" TInt64)
        , ILdArg 0, ILdArg 3, IStFld (FieldRefSite conDataRef "x1" TInt64)
        , ILdArg 0, ILdArg 4, IStFld (FieldRefSite conDataRef "x2" TInt64)
        , ILdArg 0, ILdArg 5, IStFld (FieldRefSite conDataRef "d0" TFloat64)
        , ILdArg 0, ILdArg 6, IStFld (FieldRefSite conDataRef "r0" TObject)
        , ILdArg 0, ILdArg 7, IStFld (FieldRefSite conDataRef "r1" TObject)
        , ILdArg 0, ILdArg 8, IStFld (FieldRefSite conDataRef "r2" TObject)
        , ILdArg 0, ILdArg 9, IStFld (FieldRefSite conDataRef "r3" TObject)
        , ILdArg 0, ILdArg 10, IStFld (FieldRefSite conDataRef "r4" TObject)
        , ILdArg 0, ILdArg 11, IStFld (FieldRefSite conDataRef "r5" TObject)
        , ILdArg 0, ILdArg 12, IStFld (FieldRefSite conDataRef "r6" TObject)
        , ILdArg 0, ILdArg 13, IStFld (FieldRefSite conDataRef "r7" TObject)
        , ILdArg 0, ILdArg 14, IStFld conDataRest
        , IRet
        ])
  , mkMethod "GetTag" TInt32 [] False [ILdArg 0, ILdFld conDataTag, IRet]
  ]

-- ------------------------------------------------------- ValueTuple2

valueTuple2Ref :: CilTypeRef
valueTuple2Ref = rtsRef "ValueTuple2"

valueTuple2Ctor :: CallSite
valueTuple2Ctor =
  CallSite valueTuple2Ref ".ctor" True [] TVoid [TObject, TObject]

-- | Day-2 @$unboxed@ pair carrier: GHC @(# a, b #)@ values (including
-- @(# State# s, a #)@, whose state lane holds null) lower to this
-- two-object carrier. Both lanes are @initonly@: pairs are built once
-- in multi-alternative case position and only projected afterwards.
valueTuple2Def :: CilTypeDef
valueTuple2Def = mkClass "ValueTuple2" True False
  [ CilField "item1" TObject False True True
  , CilField "item2" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid [("item1", TObject), ("item2", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1
        , IStFld (FieldRefSite valueTuple2Ref "item1" TObject)
        , ILdArg 0, ILdArg 2
        , IStFld (FieldRefSite valueTuple2Ref "item2" TObject)
        , IRet
        ])
  ]

-- Note [Value-tuple structs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Unboxed pairs @(# a, b #)@ lower onto these nine sealed value types
-- instead of the heap-allocated @ValueTuple2@ reference carrier
-- whenever both lanes canonicalize (see 'JstgToCil.vtPairType'):
-- @I@ lanes hold widened @int64@, @F@ lanes hold @float64@, and @O@
-- lanes hold @object@ references. Construction is @newobj@ on the
-- value type (ECMA-335 III.4.21: no GC-heap allocation, the value is
-- created inline on the evaluation stack); projection is @ldfld@
-- off the stack value or a struct-typed local. Lane widening and
-- narrowing mirror the canonical boxing pair exactly (@int32@
-- widens with @conv.i8@, projects back with @conv.i4@; @float32@
-- widens with @conv.r8@), so values are bit-for-bit identical to the
-- boxed carrier. Higher-order and generic-apply boundaries keep the
-- exact boxed fallback ('JstgToCil' boxes the struct with @box@
-- wherever a lane must ride @object@), and arities other than two
-- keep the nested @ValueTuple2@ carrier untouched.
vt2IIDef :: CilTypeDef
vt2IIDef = mkVt2 "Vt2II" TInt64 TInt64

vt2IFDef :: CilTypeDef
vt2IFDef = mkVt2 "Vt2IF" TInt64 TFloat64

vt2IODef :: CilTypeDef
vt2IODef = mkVt2 "Vt2IO" TInt64 TObject

vt2FIDef :: CilTypeDef
vt2FIDef = mkVt2 "Vt2FI" TFloat64 TInt64

vt2FFDef :: CilTypeDef
vt2FFDef = mkVt2 "Vt2FF" TFloat64 TFloat64

vt2FODef :: CilTypeDef
vt2FODef = mkVt2 "Vt2FO" TFloat64 TObject

vt2OIDef :: CilTypeDef
vt2OIDef = mkVt2 "Vt2OI" TObject TInt64

vt2OFDef :: CilTypeDef
vt2OFDef = mkVt2 "Vt2OF" TObject TFloat64

vt2OODef :: CilTypeDef
vt2OODef = mkVt2 "Vt2OO" TObject TObject

-- | One two-lane value-tuple struct: two @initonly@ fields plus the
-- instance @.ctor@ that publishes them. The base-constructor call
-- matches every other RTS carrier; old C# compilers emitted the same
-- shape and it verifies on real CoreCLR.
mkVt2 :: String -> CilType -> CilType -> CilTypeDef
mkVt2 name t1 t2 =
  let ref = rtsRef name
   in mkStruct name
        [ CilField "item1" t1 False True True
        , CilField "item2" t2 False True True
        ]
        [ mkMethod ".ctor" TVoid [("item1", t1), ("item2", t2)] False
            (baseCtorCall ++
              [ ILdArg 0, ILdArg 1
              , IStFld (FieldRefSite ref "item1" t1)
              , ILdArg 0, ILdArg 2
              , IStFld (FieldRefSite ref "item2" t2)
              , IRet
              ])
        ]

-- ------------------------------------------------------ GhcByteArray

byteArrayRef :: CilTypeRef
byteArrayRef = rtsRef "GhcByteArray"

byteArrayBuf :: FieldRefSite
byteArrayBuf = FieldRefSite byteArrayRef "buf" (TSzArray TObject)

byteArrayLen :: FieldRefSite
byteArrayLen = FieldRefSite byteArrayRef "nbytes" TInt32

byteArrayObuf :: FieldRefSite
byteArrayObuf = FieldRefSite byteArrayRef "obuf" (TSzArray TObject)

byteArrayPinned :: FieldRefSite
byteArrayPinned = FieldRefSite byteArrayRef "pinned" TInt32

byteArrayCtor :: CallSite
byteArrayCtor = CallSite byteArrayRef ".ctor" True [] TVoid [TInt32]

-- | Managed pointer to word slot @i@ of the 'GhcByteArray' in
-- argument @a@: the @ref object@ the 'Interlocked' and 'Volatile'
-- sites take.
wordSlotAddr :: Word32 -> Word32 -> [CilInstr]
wordSlotAddr a i =
  [ ILdArg a, ILdFld byteArrayBuf, ILdArg i, IConv ConvI4, ILdElemA TObject ]

-- | @Interlocked.Exchange<object>@: the sequentially consistent
-- word store of @atomicWriteIntArray#@.
byteArrayExchangeSite :: CallSite
byteArrayExchangeSite = CallSite sysInterlocked "Exchange" False
  [TObject] (TMVar 0) [TByRef (TMVar 0), TMVar 0]

-- Note [Interlocked Word-Lane Atomics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A 'GhcByteArray' word is a boxed @int64@ in an @object[]@ slot, and
-- every store allocates a fresh box, so the slot's /reference/ is a
-- version stamp: the lock-free read-modify-write is the classic
-- compare-and-swap loop on the reference, with no ABA hazard (a box
-- is never reused while a loop holds it). 'AtomicCas' and
-- 'AtomicFetch' read the box with @Volatile.Read@, derive the new
-- word, and publish a fresh box with @Interlocked.CompareExchange@;
-- a lost race re-reads and retries, so the returned previous word is
-- the one the winning exchange actually replaced (@casIntArray#@ and
-- @fetch*IntArray#@ semantics). 'AtomicRead' is an acquire load and
-- 'AtomicWrite' an @Interlocked.Exchange@ (the full fence GHC gives
-- @atomicWriteIntArray#@). Plain 'GetWord'/'SetWord' keep their
-- non-atomic lanes. The sub-word lanes pack several bytes into one
-- box and keep their existing non-atomic read-modify-write.

-- | Build a static helper method with explicit locals.
mkStaticLocals :: String -> CilType -> [(String, CilType)] -> [CilLocal]
  -> [CilInstr] -> CilMethod
mkStaticLocals name ret params locals body =
  CilMethod name ret params True True False True locals Nothing body Nothing False

-- | @ByteArray#@\/@MutableByteArray#@ backing store: one @object[]@
-- slot per 8-byte word holding a boxed @int64@ (so every access uses
-- the reference-element opcodes the differential oracle already
-- models), plus the byte length. @Freeze@ copies the elements, so a
-- frozen array never observes a later mutation of its source. Fresh
-- slots are zero-initialized: 'SetByte' is a read-modify-write over
-- the packed word, and both real CLR reference arrays and this
-- carrier start life as null, which 'GetWord' cannot unbox. (GHC
-- proper leaves fresh arrays undefined; zero is the deterministic
-- representative, and every kernel writes before it reads.)
--
-- The parallel object lane (@obuf@, one slot per byte for
-- @Addr#@\/@StablePtr#@ elements) is lazy: the constructor leaves it
-- null, 'GetObj' reads null as null (exactly the zero-initialized
-- array it replaces), and 'SetObj' allocates the full-length array
-- on first use, so pure-byte arrays (the canonical bulk-copy and
-- compare workloads) never allocate, zero, or freeze-copy two
-- megabytes of object slots per 256 KiB of payload (see Note [Lazy
-- object lane] below).
--
-- Note [Resize Mutable Byte Array]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC's @resizeMutableByteArray#@ may either resize in place or hand
-- back a fresh array; the argument must not be used afterwards. 'Resize'
-- therefore mirrors @shrinkMutableByteArray#@ when the new size does
-- not exceed the current length (same object, shorter view) and
-- otherwise allocates a zeroed array of the new size and copies the old
-- contents, leaving the extension as fresh (zero) bytes. Like
-- @copyMutableByteArray#@ the copy moves bytes only; the lazy object
-- lane of Addr#\/StablePtr# elements is not carried over.

-- Note [Pinned Byte Arrays]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- @isByteArrayPinned#@\/@isMutableByteArrayPinned#@ report whether the
-- array was requested pinned (@newPinnedByteArray#@\/
-- @newAlignedPinnedByteArray#@). Native GHC answers 1 for those and 0
-- for @newByteArray#@ regardless of size (checked against the pinned
-- @ghc -O2@), so the CLR keeps one explicit @pinned@ flag, set by
-- 'NewPinned' and carried across 'Freeze' and the growing arm of
-- 'Resize', which both allocate a fresh object. CoreCLR arrays are not
-- physically pinned here; Addr# access goes through the (array, offset)
-- pair of Note [Pointer Arithmetic on Interior Addresses].

-- Note [Lazy object lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- @obuf == null@ is the all-null object lane, by construction: 'New'
-- never allocates it, 'Freeze' propagates null instead of copying,
-- and only 'SetObj' materializes it (sized by the array's own byte
-- length, so every byte offset has its slot). Reads and copies test
-- for null first, keeping the exact zero-initialized semantics for
-- programs that never touch the lane while removing the per-array
-- @newarr@, per-freeze element copy, and the associated GC pressure
-- for programs that do not.
ghcByteArrayDef :: CilTypeDef
ghcByteArrayDef = mkClass "GhcByteArray" True False
  [ CilField "buf" (TSzArray TObject) False True False
  , CilField "nbytes" TInt32 False True False
  , CilField "obuf" (TSzArray TObject) False True False
  , CilField "pinned" TInt32 False True False
  ]
  [ (mkMethod ".ctor" TVoid [("nbytes", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 1, ILdcI4 7, IAdd, ILdcI4 8, IDiv, INewArr TObject
        , IStLoc 0
        , ILdArg 0, ILdLoc 0, IStFld byteArrayBuf
        -- See Note [Lazy object lane]: the lane starts null, stored
        -- explicitly so every field is definitely assigned (the
        -- differential oracle reads only stored fields, never
        -- implicit CLR zero-initialization).
        , ILdArg 0, ILdNull, IStFld byteArrayObuf
        -- See Note [Pinned Byte Arrays]: unpinned until 'NewPinned'.
        , ILdArg 0, ILdcI4 0, IStFld byteArrayPinned
        , ILdArg 0, ILdArg 1, IStFld byteArrayLen
        , ILdcI4 0, IStLoc 1
        , ILabel (Label "fill$loop")
        , ILdLoc 1
        , ILdArg 1, ILdcI4 7, IAdd, ILdcI4 8, IDiv
        , IBge (Label "fill$done")
        , ILdLoc 0, ILdLoc 1, ILdcI8 0, IBox TInt64
        , IStElem ElemRef
        , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
        , IBr (Label "fill$loop")
        , ILabel (Label "fill$done")
        , IRet
        ]))
      { metLocals = [CilLocal TObject False, CilLocal TInt32 False] }
  , mkMethod "New" (TClass byteArrayRef) [("nbytes", TInt32)] True
      [ ILdArg 0, INewObj byteArrayCtor, IRet ]
  -- See Note [Pinned Byte Arrays].
  , mkStaticLocals "NewPinned" (TClass byteArrayRef) [("nbytes", TInt32)]
      [CilLocal (TClass byteArrayRef) False]
      [ ILdArg 0, INewObj byteArrayCtor, IStLoc 0
      , ILdLoc 0, ILdcI4 1, IStFld byteArrayPinned
      , ILdLoc 0, IRet ]
  , mkMethod "IsPinned" TInt32 [("arr", TClass byteArrayRef)] True
      [ ILdArg 0, ILdFld byteArrayPinned, IRet ]
  , mkMethod "GetLen" TInt32 [("arr", TClass byteArrayRef)] True
      [ ILdArg 0, ILdFld byteArrayLen, IRet ]
  , mkMethod "GetWord" TInt64
      [("arr", TClass byteArrayRef), ("i", TInt64)] True
      [ ILdArg 0, ILdFld byteArrayBuf
      , ILdArg 1, IConv ConvI4, ILdElem ElemRef
      , IUnboxAny TInt64, IRet
      ]
  , mkMethod "SetWord" TVoid
      [("arr", TClass byteArrayRef), ("i", TInt64), ("v", TInt64)] True
      [ ILdArg 0, ILdFld byteArrayBuf
      , ILdArg 1, IConv ConvI4, ILdArg 2, IBox TInt64
      , IStElem ElemRef, IRet
      ]
  -- See Note [Interlocked Word-Lane Atomics].
  , mkMethod "AtomicRead" TInt64
      [("arr", TClass byteArrayRef), ("i", TInt64)] True
      (wordSlotAddr 0 1 ++
        [ ICall thunkReadSite, IUnboxAny TInt64, IRet ])
  , mkMethod "AtomicWrite" TVoid
      [("arr", TClass byteArrayRef), ("i", TInt64), ("v", TInt64)] True
      (wordSlotAddr 0 1 ++
        [ ILdArg 2, IBox TInt64, ICall byteArrayExchangeSite, IPop, IRet ])
  , mkStaticLocals "AtomicCas" TInt64
      [ ("arr", TClass byteArrayRef), ("i", TInt64)
      , ("expected", TInt64), ("new", TInt64) ]
      [CilLocal TObject False, CilLocal TInt64 False]
      ([ ILabel (Label "acas$loop") ] ++ wordSlotAddr 0 1 ++
        [ ICall thunkReadSite, IStLoc 0
        , ILdLoc 0, IUnboxAny TInt64, IStLoc 1
        , ILdLoc 1, ILdArg 2, ICeq, IBrFalse (Label "acas$done") ] ++
        wordSlotAddr 0 1 ++
        [ ILdArg 3, IBox TInt64, ILdLoc 0
        , ICall thunkCasSite, ILdLoc 0, IBeq (Label "acas$done")
        , IBr (Label "acas$loop")
        , ILabel (Label "acas$done"), ILdLoc 1, IRet ])
  , mkStaticLocals "AtomicFetch" TInt64
      [ ("arr", TClass byteArrayRef), ("i", TInt64)
      , ("op", TInt32), ("v", TInt64) ]
      [CilLocal TObject False, CilLocal TInt64 False]
      ([ ILabel (Label "afetch$loop") ] ++ wordSlotAddr 0 1 ++
        [ ICall thunkReadSite, IStLoc 0
        , ILdLoc 0, IUnboxAny TInt64, IStLoc 1 ] ++
        wordSlotAddr 0 1 ++
        [ ILdLoc 1, ILdArg 2, ILdArg 3
        , ICall (CallSite byteArrayRef "AtomicOp" False []
            TInt64 [TInt64, TInt32, TInt64])
        , IBox TInt64, ILdLoc 0
        , ICall thunkCasSite, ILdLoc 0, IBeq (Label "afetch$done")
        , IBr (Label "afetch$loop")
        , ILabel (Label "afetch$done"), ILdLoc 1, IRet ])
  -- Operator table for 'AtomicFetch': 0 add, 1 sub, 2 and, 3 or,
  -- 4 xor, 5 nand (the order of the @fetch*IntArray#@ primops).
  , mkMethod "AtomicOp" TInt64
      [("old", TInt64), ("op", TInt32), ("v", TInt64)] True
      [ ILdArg 1, ILdcI4 0, IBeq (Label "aop$add")
      , ILdArg 1, ILdcI4 1, IBeq (Label "aop$sub")
      , ILdArg 1, ILdcI4 2, IBeq (Label "aop$and")
      , ILdArg 1, ILdcI4 3, IBeq (Label "aop$or")
      , ILdArg 1, ILdcI4 4, IBeq (Label "aop$xor")
      , ILdArg 0, ILdArg 2, IAnd, INot, IRet
      , ILabel (Label "aop$add"), ILdArg 0, ILdArg 2, IAdd, IRet
      , ILabel (Label "aop$sub"), ILdArg 0, ILdArg 2, ISub, IRet
      , ILabel (Label "aop$and"), ILdArg 0, ILdArg 2, IAnd, IRet
      , ILabel (Label "aop$or"), ILdArg 0, ILdArg 2, IOr, IRet
      , ILabel (Label "aop$xor"), ILdArg 0, ILdArg 2, IXor, IRet
      ]
  , mkStaticLocals "GetByte" TInt64
      [("arr", TClass byteArrayRef), ("i", TInt64)]
      [CilLocal TInt64 False, CilLocal TInt64 False, CilLocal TInt64 False]
      [ ILdArg 1, ILdcI8 3, IShrUn, IStLoc 0
      , ILdArg 0, ILdFld byteArrayBuf
      , ILdLoc 0, IConv ConvI4, ILdElem ElemRef
      , IUnboxAny TInt64, IStLoc 1
      , ILdArg 1, ILdcI8 7, IAnd, ILdcI8 3, IShl, IStLoc 2
      , ILdLoc 1, ILdLoc 2, IShrUn, ILdcI8 255, IAnd, IRet
      ]
  , mkStaticLocals "SetByte" TVoid
      [("arr", TClass byteArrayRef), ("i", TInt64), ("v", TInt64)]
      [CilLocal TInt64 False, CilLocal TInt64 False
      , CilLocal TInt64 False, CilLocal TInt64 False]
      [ ILdArg 1, ILdcI8 3, IShrUn, IStLoc 0
      , ILdArg 0, ILdFld byteArrayBuf
      , ILdLoc 0, IConv ConvI4, ILdElem ElemRef
      , IUnboxAny TInt64, IStLoc 1
      , ILdArg 1, ILdcI8 7, IAnd, ILdcI8 3, IShl, IStLoc 2
      , ILdcI8 255, ILdLoc 2, IShl, INot, ILdLoc 1, IAnd, IStLoc 3
      , ILdArg 0, ILdLoc 0, IConv ConvI8
      , ILdArg 2, ILdcI8 255, IAnd, ILdLoc 2, IShl, ILdLoc 3, IOr
      , ICall (CallSite byteArrayRef "SetWord" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , IRet
      ]
  -- | Bulk copy: when @(srcOff, dstOff, n)@ are all word-aligned
  -- the words move through 'GetWord'\/'SetWord' (one iteration per
  -- 8 bytes, no masking); any low 3 bits set anywhere take the exact
  -- byte loop instead. Same-array overlap with @dstOff > srcOff@
  -- takes the backward byte loop above (memmove semantics);
  -- every other shape runs low-to-high (only bytes move here;
  -- the object lane copies separately in 'Freeze').
  -- See Note [Lazy object lane].
  , mkStaticLocals "Copy" TVoid
      [ ("src", TClass byteArrayRef), ("srcOff", TInt64)
      , ("dst", TClass byteArrayRef), ("dstOff", TInt64)
      , ("n", TInt64)
      ] [CilLocal TInt64 False, CilLocal TInt64 False
        , CilLocal TInt64 False, CilLocal TInt64 False]
      -- Overlap (memmove) guard: same array, @dstOff > srcOff@ and
      -- @dstOff - srcOff < n@ copy backwards, else the forward
      -- word\/byte loops below would overwrite unread source bytes.
      [ ILdArg 0, ILdArg 2, ICeq, IBrFalse (Label "copy$fwd")
      , ILdArg 3, ILdArg 1, ICgt, IBrFalse (Label "copy$fwd")
      , ILdArg 3, ILdArg 1, ISub, ILdArg 4, IBge (Label "copy$fwd")
      , ILdArg 4, IStLoc 0
      , ILabel (Label "copy$backLoop")
      , ILdLoc 0, ILdcI8 0, ICeq, IBrTrue (Label "copy$done")
      , ILdLoc 0, ILdcI8 1, ISub, IStLoc 0
      , ILdArg 2, ILdArg 3, ILdLoc 0, IAdd
      , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , IBr (Label "copy$backLoop")
      , ILabel (Label "copy$fwd")
      , ILdArg 1, ILdArg 3, IOr, ILdArg 4, IOr, ILdcI8 7, IAnd
      , IBrTrue (Label "copy$loop")
      , ILdArg 1, ILdcI8 3, IShrUn, IStLoc 1
      , ILdArg 3, ILdcI8 3, IShrUn, IStLoc 2
      , ILdArg 4, ILdcI8 3, IShrUn, IStLoc 3
      , ILdcI8 0, IStLoc 0
      , ILabel (Label "copy$wordLoop")
      , ILdLoc 0, ILdLoc 3, IBge (Label "copy$done")
      , ILdArg 2, ILdLoc 2, ILdLoc 0, IAdd
      , ILdArg 0, ILdLoc 1, ILdLoc 0, IAdd
      , ICall (CallSite byteArrayRef "GetWord" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ICall (CallSite byteArrayRef "SetWord" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, ILdcI8 1, IAdd, IStLoc 0
      , IBr (Label "copy$wordLoop")
      , ILabel (Label "copy$loop")
      , ILdcI8 0, IStLoc 0
      , ILabel (Label "copy$byteLoop")
      , ILdLoc 0, ILdArg 4, IBge (Label "copy$done")
      , ILdArg 2, ILdArg 3, ILdLoc 0, IAdd
      , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, ILdcI8 1, IAdd, IStLoc 0
      , IBr (Label "copy$byteLoop")
      , ILabel (Label "copy$done"), IRet
      ]
  , mkStaticLocals "Freeze" (TClass byteArrayRef)
      [("arr", TClass byteArrayRef)]
      [CilLocal (TClass byteArrayRef) False, CilLocal TInt64 False]
      [ ILdArg 0, ILdFld byteArrayLen
      , ICall (CallSite byteArrayRef "New" False []
          (TClass byteArrayRef) [TInt32])
      , IStLoc 0
      , ILdLoc 0, ILdArg 0, ILdFld byteArrayPinned, IStFld byteArrayPinned
      , ILdArg 0, ILdcI8 0, ILdLoc 0, ILdcI8 0
      , ILdArg 0, ILdFld byteArrayLen, IConv ConvI8
      , ICall (CallSite byteArrayRef "Copy" False [] TVoid
          [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64])
      -- Snapshot the object lane alongside the bytes: frozen
      -- 'Addr#'/'StablePtr#' cells must observe the frozen array
      -- (see Note [Unboxed Element Lanes]). The parallel 'obuf'
      -- carries one slot per byte, so the full length copies; a null
      -- source lane stays null in the frozen array, which skips the
      -- copy entirely for pure-byte arrays.
      -- See Note [Lazy object lane].
      , ILdArg 0, ILdFld byteArrayObuf
      , IBrFalse (Label "freeze$objDone")
      , ILdLoc 0, ILdArg 0, ILdFld byteArrayLen
      , INewArr TObject, IStFld byteArrayObuf
      , ILdcI8 0, IStLoc 1
      , ILabel (Label "freeze$obj")
      , ILdLoc 1, ILdArg 0, ILdFld byteArrayLen, IConv ConvI8
      , IBge (Label "freeze$objDone")
      , ILdLoc 0, ILdFld byteArrayObuf
      , ILdLoc 1, IConv ConvI4
      , ILdArg 0, ILdFld byteArrayObuf
      , ILdLoc 1, IConv ConvI4, ILdElem ElemRef
      , IStElem ElemRef
      , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
      , IBr (Label "freeze$obj")
      , ILabel (Label "freeze$objDone")
      , ILdLoc 0, IRet
      ]
  , mkMethod "Shrink" TVoid
      [("arr", TClass byteArrayRef), ("nbytes", TInt32)] True
      [ ILdArg 1, ILdArg 0, ILdFld byteArrayLen, IBge (Label "shrink$done")
      , ILdArg 0, ILdArg 1, IStFld byteArrayLen
      , ILabel (Label "shrink$done"), IRet
      ]
  -- See Note [Resize Mutable Byte Array]: shrink in place or grow by
  -- reallocating and copying the old contents.
  , (mkMethod "Resize" (TClass byteArrayRef)
      [("arr", TClass byteArrayRef), ("nbytes", TInt32)] True
      [ ILdArg 1, ILdArg 0, ILdFld byteArrayLen, IBgt (Label "resize$grow")
      , ILdArg 0, ILdArg 1, IStFld byteArrayLen
      , ILdArg 0, IRet
      , ILabel (Label "resize$grow")
      , ILdArg 1, INewObj byteArrayCtor, IStLoc 0
      , ILdLoc 0, ILdArg 0, ILdFld byteArrayPinned, IStFld byteArrayPinned
      , ILdArg 0, ILdcI8 0, ILdLoc 0, ILdcI8 0
      , ILdArg 0, ILdFld byteArrayLen, IConv ConvI8
      , ICall (CallSite byteArrayRef "Copy" False [] TVoid
          [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, IRet
      ])
      { metLocals = [CilLocal (TClass byteArrayRef) False] }
  -- | Object lane for @Addr#@\/@StablePtr#@ elements addressed by byte
  -- offset (lazy parallel @obuf@: null reads as null, so no init loop
  -- is needed; the first 'SetObj' materializes the full-length array,
  -- see Note [Lazy object lane]).
  , mkMethod "GetObj" TObject
      [("arr", TClass byteArrayRef), ("i", TInt64)] True
      [ ILdArg 0, IVolatile (ILdFld byteArrayObuf)
      , IDup, IBrTrue (Label "getobj$have")
      , IPop, ILdNull, IRet
      , ILabel (Label "getobj$have")
      , ILdArg 1, IConv ConvI4, ILdElem ElemRef
      , IRet
      ]
  , mkMethod "SetObj" TVoid
      [("arr", TClass byteArrayRef), ("i", TInt64), ("v", TObject)] True
      [ ILdArg 0, IVolatile (ILdFld byteArrayObuf)
      , IBrTrue (Label "setobj$have")
      , ILdArg 0, ILdArg 0, ILdFld byteArrayLen
      , INewArr TObject, IStFld byteArrayObuf
      , ILabel (Label "setobj$have")
      , ILdArg 0, IVolatile (ILdFld byteArrayObuf)
      , ILdArg 1, IConv ConvI4, ILdArg 2
      , IStElem ElemRef, IRet
      ]
  -- | Byte fill for @setAddrRange#@ (volatile release per byte;
  -- single-capability exact).
  , mkStaticLocals "Fill" TVoid
      [ ("arr", TClass byteArrayRef), ("off", TInt64)
      , ("n", TInt64), ("byte", TInt64)
      ] [CilLocal TInt64 False]
      [ ILdcI8 0, IStLoc 0
      , ILabel (Label "fillr$loop")
      , ILdLoc 0, ILdArg 2, IBge (Label "fillr$done")
      , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd, ILdArg 3
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, ILdcI8 1, IAdd, IStLoc 0
      , IBr (Label "fillr$loop")
      , ILabel (Label "fillr$done"), IRet
      ]
  -- | Unaligned little-endian 32-bit load for @Int32#@\/@Word32#@\/
  -- @Char#@\/@WideChar#@ @*OffAddr#@ primops (any byte offset; exact
  -- on little-endian hosts, which covers the supported profiles).
  , mkStaticLocals "GetWord32U" TInt64
      [("arr", TClass byteArrayRef), ("i", TInt64)]
      [CilLocal TInt64 False, CilLocal TInt64 False]
      [ ILdArg 0, ILdArg 1
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , IStLoc 0
      , ILdArg 0, ILdArg 1, ILdcI8 1, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ILdcI8 8, IShl, ILdLoc 0, IOr, IStLoc 0
      , ILdArg 0, ILdArg 1, ILdcI8 2, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ILdcI8 16, IShl, ILdLoc 0, IOr, IStLoc 0
      , ILdArg 0, ILdArg 1, ILdcI8 3, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ILdcI8 24, IShl, ILdLoc 0, IOr, IStLoc 1
      , ILdLoc 1, IRet
      ]
  , mkStaticLocals "SetWord32U" TVoid
      [ ("arr", TClass byteArrayRef), ("i", TInt64), ("v", TInt64) ]
      [CilLocal TInt64 False]
      [ ILdArg 0, ILdArg 1, ILdArg 2, ILdcI8 255, IAnd
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdArg 0, ILdArg 1, ILdcI8 1, IAdd
      , ILdArg 2, ILdcI8 8, IShrUn, ILdcI8 255, IAnd
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdArg 0, ILdArg 1, ILdcI8 2, IAdd
      , ILdArg 2, ILdcI8 16, IShrUn, ILdcI8 255, IAnd
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdArg 0, ILdArg 1, ILdcI8 3, IAdd
      , ILdArg 2, ILdcI8 24, IShrUn, ILdcI8 255, IAnd
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , IRet
      ]
  -- | Unaligned little-endian 64-bit load\/store for word-sized
  -- @*OffAddr#@ primops at arbitrary byte offsets.
  , mkStaticLocals "GetWordU" TInt64
      [("arr", TClass byteArrayRef), ("i", TInt64)]
      [CilLocal TInt64 False, CilLocal TInt64 False]
      [ ILdArg 0, ILdArg 1
      , ICall (CallSite byteArrayRef "GetWord32U" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , IStLoc 0
      , ILdArg 0, ILdArg 1, ILdcI8 4, IAdd
      , ICall (CallSite byteArrayRef "GetWord32U" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ILdcI8 32, IShl, ILdLoc 0, IOr, IStLoc 1
      , ILdLoc 1, IRet
      ]
  , mkStaticLocals "SetWordU" TVoid
      [ ("arr", TClass byteArrayRef), ("i", TInt64), ("v", TInt64) ]
      [CilLocal TInt64 False]
      [ ILdArg 0, ILdArg 1, ILdArg 2, ILdcI8 4294967295, IAnd
      , ICall (CallSite byteArrayRef "SetWord32U" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdArg 0, ILdArg 1, ILdcI8 4, IAdd
      , ILdArg 2, ILdcI8 32, IShrUn
      , ICall (CallSite byteArrayRef "SetWord32U" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , IRet
      ]
  -- | Memory copy between address ranges for @copyAddrToAddr#@ and
  -- @copyAddrToByteArray#@ (byte-exact; overlap resolves
  -- low-to-high, matching the non-overlapping primop; overlapping
  -- copies use the same direction as the existing @Copy@).
  , mkStaticLocals "Blit" TVoid
      [ ("src", TClass byteArrayRef), ("srcOff", TInt64)
      , ("dst", TClass byteArrayRef), ("dstOff", TInt64)
      , ("n", TInt64)
      ] [CilLocal TInt64 False]
      [ ILdcI8 0, IStLoc 0
      , ILabel (Label "blit$loop")
      , ILdLoc 0, ILdArg 4, IBge (Label "blit$done")
      , ILdArg 2, ILdArg 3, ILdLoc 0, IAdd
      , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, ILdcI8 1, IAdd, IStLoc 0
      , IBr (Label "blit$loop")
      , ILabel (Label "blit$done"), IRet
      ]
  ]

-- -------------------------------------------------------- GhcMutVar

mutVarRef :: CilTypeRef
mutVarRef = rtsRef "GhcMutVar"

mutVarCell :: FieldRefSite
mutVarCell = FieldRefSite mutVarRef "cell" TObject

-- | @MutVar#@ cell: a single GC-tracked object slot with acquire
-- (read) and release (write) field semantics at the CIL level
-- (@volatile.@ prefix: ARM64 @ldar@\/@stlr@, since ECMA-335
-- @initonly@ carries no release fence on ARM64 CoreCLR unlike JVM
-- JLS 17.5 @final@). The strict @atomicModifyMutVar2#@ step is
-- inlined by the lowerer as a direct call of the known update
-- function, so no helper is needed here. @Swap@ serves
-- @atomicSwapMutVar#@ with read-modify-write order (exact under the
-- single-capability model; multi-cap needs @INV-RTS-004@ CAS).
-- @CompareExchange@ serves @casMutVar#@ the same way (compare on
-- reference equality, conditional store, previous value out).
ghcMutVarDef :: CilTypeDef
ghcMutVarDef = mkClass "GhcMutVar" True False
  [ CilField "cell" TObject False True False ]
  [ mkMethod ".ctor" TVoid [("value", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IVolatile (IStFld mutVarCell), IRet ])
  , mkMethod "New" (TClass mutVarRef) [("value", TObject)] True
      [ ILdArg 0
      , INewObj (CallSite mutVarRef ".ctor" True [] TVoid [TObject])
      , IRet
      ]
  , mkMethod "Read" TObject [("mv", TClass mutVarRef)] True
      [ ILdArg 0, IVolatile (ILdFld mutVarCell), IRet ]
  , mkMethod "Write" TVoid
      [("mv", TClass mutVarRef), ("value", TObject)] True
      [ ILdArg 0, ILdArg 1, IVolatile (IStFld mutVarCell), IRet ]
  , mkStaticLocals "Swap" TObject
      [("mv", TClass mutVarRef), ("value", TObject)] [CilLocal TObject False]
      [ ILdArg 0, IVolatile (ILdFld mutVarCell), IStLoc 0
      , ILdArg 0, ILdArg 1, IVolatile (IStFld mutVarCell)
      , ILdLoc 0, IRet
      ]
  -- | Single-capability compare-exchange for @casMutVar#@ (see Note
  -- [MutVar Compare-Exchange] in 'JstgToCil'): the observed cell
  -- contents ride one local; the conditional store fires only on
  -- reference equality (@ceq@) with the expected value, and the
  -- method returns the previously stored value. No preemptive writer
  -- can interleave on this tier, so the read-compare-write is exact;
  -- true multi-capability atomicity needs the @INV-RTS-004@ CAS lane.
  -- Zero-alloc: one object local, no carrier, no boxing (the cell
  -- already holds objects). The taken and the skipped path converge
  -- with exactly the observed value on the stack, so the writer's
  -- computed @maxstack@ agrees on both arms.
  , mkStaticLocals "CompareExchange" TObject
      [("mv", TClass mutVarRef), ("expected", TObject), ("value", TObject)]
      [CilLocal TObject False]
      [ ILdArg 0, IVolatile (ILdFld mutVarCell), IStLoc 0
      , ILdLoc 0, ILdArg 1, ICeq, IBrFalse (Label "cmpx$skip")
      , ILdArg 0, ILdArg 2, IVolatile (IStFld mutVarCell)
      , ILabel (Label "cmpx$skip")
      , ILdLoc 0, IRet
      ]
  ]

-- ----------------------------------------------------------- GhcMVar

mvarRef :: CilTypeRef
mvarRef = rtsRef "GhcMVar"

mvarCell :: FieldRefSite
mvarCell = FieldRefSite mvarRef "cell" TObject

mvarFull :: FieldRefSite
mvarFull = FieldRefSite mvarRef "full" TInt32

-- Note [Blocking MVar Takes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GhcMVar.Take' blocks while the cell is empty instead of throwing:
-- it holds the cell through 'Monitor.Enter', dequeues while full,
-- else 'Monitor.Wait' releases the hold and sleeps until a 'Put'
-- 'Monitor.PulseAll' wakes it, then the loop rechecks the flag (a
-- spurious wakeup can never take from empty). 'Put' takes the same
-- hold so a store can never slip between the flag check and the
-- wait (no lost wakeup). The CIL model has no exception-handling
-- clauses (see the deliberate omissions in 'CilAst'), so the hold
-- is released on the fall-through paths only: there is no async
-- delivery into a blocked 'Take' on this backend, matching the
-- scheduler model where Haskell blocking lives on the explicit
-- fiber stack. A take with no live producer blocks forever instead
-- of raising blocked-indefinitely (the backend has no GC-liveness
-- oracle); single-threaded simulation reports the same hang as fuel
-- exhaustion, never a fabricated value.

-- Note [Blocking MVar Puts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The symmetric half of Note [Blocking MVar Takes]: 'Put' waits
-- while the cell is full instead of overwriting the live payload
-- (native @putMVar#@ blocks until the cell is empty), and 'Peek'
-- (@readMVar#@) waits while empty without clearing the cell. Both
-- hold the same 'Monitor' hold and recheck the flag after every
-- 'Wait', so a spurious wakeup can never store over a value or
-- read from empty, and no lost wakeup can slip between the check
-- and the sleep. In the single-threaded simulator 'Wait' is an
-- immediate spurious wakeup, so a blocking 'Put' on a full cell
-- (or 'Peek' on an empty one) exhausts fuel loudly instead of
-- fabricating a value -- the same contract as a blocking 'Take'.

-- | Blocking @MVar#@: a cell plus a full\/empty flag under a
-- 'Monitor' hold on the cell object (see Note [Blocking MVar Takes]).
-- @Take@ waits while empty and dequeues while full; @Put@ stores and
-- wakes every waiter. @TryTake@ reports @(flag, value)@ through the
-- @$unboxed@ pair carrier instead and never blocks.
ghcMVarDef :: CilTypeDef
ghcMVarDef = mkClass "GhcMVar" True False
  [ CilField "cell" TObject False True False
  , CilField "full" TInt32 False True False
  ]
  [ mkMethod ".ctor" TVoid [("value", TObject), ("full", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IVolatile (IStFld mvarCell)
        , ILdArg 0, ILdArg 2, IVolatile (IStFld mvarFull)
        , IRet
        ])
  , mkMethod "New" (TClass mvarRef) [("value", TObject)] True
      [ ILdArg 0, ILdcI4 1
      , INewObj (CallSite mvarRef ".ctor" True [] TVoid [TObject, TInt32])
      , IRet
      ]
  , mkMethod "NewEmpty" (TClass mvarRef) [] True
      [ ILdNull, ILdcI4 0
      , INewObj (CallSite mvarRef ".ctor" True [] TVoid [TObject, TInt32])
      , IRet
      ]
  -- | Blocking put (see Note [Blocking MVar Puts]): hold the cell,
  -- store while empty, else 'Monitor.Wait' until a 'Take' frees it.
  , mkStaticLocals "Put" TVoid
      [("mv", TClass mvarRef), ("value", TObject)] []
      [ ILdArg 0, ICall monitorEnterSite
      , ILabel (Label "put$loop")
      , ILdArg 0, IVolatile (ILdFld mvarFull), IBrTrue (Label "put$wait")
      , ILdArg 0, ILdArg 1, IVolatile (IStFld mvarCell)
      , ILdArg 0, ILdcI4 1, IVolatile (IStFld mvarFull)
      , ILdArg 0, ICall monitorPulseAllSite
      , ILdArg 0, ICall monitorExitSite
      , IRet
      , ILabel (Label "put$wait")
      , ILdArg 0, ICall monitorWaitSite, IPop
      , IBr (Label "put$loop")
      ]
  -- | Non-destructive peek for @readMVar#@: waits while empty, then
  -- returns the payload without clearing the cell (see Note
  -- [Blocking MVar Puts]).
  , mkStaticLocals "Peek" TObject
      [("mv", TClass mvarRef)] [CilLocal TObject False]
      [ ILdArg 0, ICall monitorEnterSite
      , ILabel (Label "peek$loop")
      , ILdArg 0, IVolatile (ILdFld mvarFull), IBrFalse (Label "peek$wait")
      , ILdArg 0, IVolatile (ILdFld mvarCell), IStLoc 0
      , ILdArg 0, ICall monitorExitSite
      , ILdLoc 0, IRet
      , ILabel (Label "peek$wait")
      , ILdArg 0, ICall monitorWaitSite, IPop
      , IBr (Label "peek$loop")
      ]
  -- | @tryPutMVar#@: @1@ on success, @0@ when full. Takes the
  -- cell hold like 'Put' so a successful store always pulses (no
  -- lost wakeup for a 'Take' waiter); the failure path still
  -- reports without blocking.
  , mkStaticLocals "TryPut" TInt32
      [("mv", TClass mvarRef), ("value", TObject)] []
      [ ILdArg 0, ICall monitorEnterSite
      , ILdArg 0, IVolatile (ILdFld mvarFull)
      , IBrTrue (Label "tryput$full")
      , ILdArg 0, ILdArg 1, IVolatile (IStFld mvarCell)
      , ILdArg 0, ILdcI4 1, IVolatile (IStFld mvarFull)
      , ILdArg 0, ICall monitorPulseAllSite
      , ILdArg 0, ICall monitorExitSite
      , ILdcI4 1, IRet
      , ILabel (Label "tryput$full")
      , ILdArg 0, ICall monitorExitSite
      , ILdcI4 0, IRet
      ]
  -- | @isEmptyMVar#@: @1@ when empty, @0@ when full.
  , mkMethod "IsEmpty" TInt32 [("mv", TClass mvarRef)] True
      [ ILdArg 0, IVolatile (ILdFld mvarFull)
      , IBrTrue (Label "isempty$full")
      , ILdcI4 1, IRet
      , ILabel (Label "isempty$full"), ILdcI4 0, IRet
      ]
  -- | Blocking take (see Note [Blocking MVar Takes]): hold the
  -- cell, dequeue while full, else 'Monitor.Wait' releases the hold
  -- and sleeps until a 'Put' pulses, then recheck. The flag check
  -- rides the loop so a spurious wakeup can never take from empty.
  , mkStaticLocals "Take" TObject
      [("mv", TClass mvarRef)] [CilLocal TObject False]
      [ ILdArg 0, ICall monitorEnterSite
      , ILabel (Label "take$loop")
      , ILdArg 0, IVolatile (ILdFld mvarFull), IBrFalse (Label "take$wait")
      , ILdArg 0, IVolatile (ILdFld mvarCell), IStLoc 0
      , ILdArg 0, ILdNull, IVolatile (IStFld mvarCell)
      , ILdArg 0, ILdcI4 0, IVolatile (IStFld mvarFull)
      , ILdArg 0, ICall monitorExitSite
      , ILdLoc 0, IRet
      , ILabel (Label "take$wait")
      , ILdArg 0, ICall monitorWaitSite, IPop
      , IBr (Label "take$loop")
      ]
  -- | Locking @tryTakeMVar#@: takes the cell hold so the
  -- check-and-dequeue stays atomic against a concurrent 'Take'
  -- (no duplicated payload); still never blocks.
  , mkStaticLocals "TryTake" (TClass valueTuple2Ref)
      [("mv", TClass mvarRef)] [CilLocal TObject False]
      [ ILdArg 0, ICall monitorEnterSite
      , ILdArg 0, IVolatile (ILdFld mvarFull), IBrFalse (Label "try$empty")
      , ILdArg 0, IVolatile (ILdFld mvarCell), IStLoc 0
      , ILdArg 0, ILdNull, IVolatile (IStFld mvarCell)
      , ILdArg 0, ILdcI4 0, IVolatile (IStFld mvarFull)
      , ILdArg 0, ICall monitorExitSite
      , ILdcI4 1, IBox TInt32, ILdLoc 0
      , INewObj valueTuple2Ctor, IRet
      , ILabel (Label "try$empty")
      , ILdArg 0, ICall monitorExitSite
      , ILdcI4 0, IBox TInt32, ILdNull
      , INewObj valueTuple2Ctor, IRet
      ]
  -- | Non-destructive @tryReadMVar#@: the flag rides the first lane,
  -- the peeked value the second.
  , mkMethod "TryRead" (TClass valueTuple2Ref)
      [("mv", TClass mvarRef)] True
      [ ILdArg 0, IVolatile (ILdFld mvarFull)
      , IBrFalse (Label "tryread$empty")
      , ILdcI4 1, IBox TInt32
      , ILdArg 0, IVolatile (ILdFld mvarCell)
      , INewObj valueTuple2Ctor, IRet
      , ILabel (Label "tryread$empty")
      , ILdcI4 0, IBox TInt32, ILdNull
      , INewObj valueTuple2Ctor, IRet
      ]
  ]

-- ------------------------------------------------------------ GhcArray

ghcArrayRef :: CilTypeRef
ghcArrayRef = rtsRef "GhcArray"

ghcArrayLen :: FieldRefSite
ghcArrayLen = FieldRefSite ghcArrayRef "len" TInt32

ghcArrayArr :: FieldRefSite
ghcArrayArr = FieldRefSite ghcArrayRef "arr" (TSzArray TObject)

-- Note [Small Array Shrink and Compare-Exchange]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @shrinkSmallMutableArray#@ truncates the logical length ('len') in
-- place and never grows (a larger request is ignored, mirroring
-- 'GhcByteArray.Shrink'); the backing @object[]@ keeps its slots, so
-- 'Freeze', 'Copy' and @sizeof@ observe only the shrunk prefix.
-- @casArray#@\/@casSmallArray#@ use 'CompareExchange': reference
-- equality (@ceq@, exactly the native pointer CAS) against the
-- expected element, conditional store, previous element out; the
-- lowerer derives the @(# flag, value #)@ result from it. Like
-- 'GhcMutVar.CompareExchange' this is single-capability exact (no
-- preemptive writer can interleave on this tier).

-- | @Array#@\/@MutableArray#@\/@SmallArray#@ carrier (one runtime type;
-- mutability is a static STG discipline, exactly like @GhcByteArray@
-- for @ByteArray#@\/@MutableByteArray#@). Elements are lifted values
-- in an @object[]@; freezing copies the elements. All accesses carry
-- @volatile.@ (shared-publication rule; the oracle executes them as
-- plain loads\/stores).
ghcArrayDef :: CilTypeDef
ghcArrayDef = mkClass "GhcArray" True False
  [ CilField "len" TInt32 False True False
  , CilField "arr" (TSzArray TObject) False True False
  ]
  [ (mkMethod ".ctor" TVoid [("n", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld ghcArrayLen
        , ILdArg 0, ILdArg 1, INewArr TObject, IStFld ghcArrayArr
        , IRet
        ]))
  , mkMethod "New" (TClass ghcArrayRef)
      [("n", TInt32), ("init", TObject)] True
      [ ILdArg 0, INewObj (CallSite ghcArrayRef ".ctor" True []
          TVoid [TInt32])
      , IStLoc 0
      , ILdLoc 0, ILdArg 1
      , ICall (CallSite ghcArrayRef "Fill" False []
          TVoid [TClass ghcArrayRef, TObject])
      , ILdLoc 0, IRet
      ]
      `withLocals` [CilLocal (TClass ghcArrayRef) False]
  , mkStaticLocals "Fill" TVoid
      [("arr", TClass ghcArrayRef), ("v", TObject)]
      [CilLocal TInt32 False]
      [ ILdcI4 0, IStLoc 0
      , ILabel (Label "arrfill$loop")
      , ILdLoc 0, ILdArg 0, IVolatile (ILdFld ghcArrayLen)
      , IBge (Label "arrfill$done")
      , ILdArg 0, IVolatile (ILdFld ghcArrayArr), ILdLoc 0, ILdArg 1
      , IStElem ElemRef
      , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
      , IBr (Label "arrfill$loop")
      , ILabel (Label "arrfill$done"), IRet
      ]
  , mkMethod "Len" TInt32 [("arr", TClass ghcArrayRef)] True
      [ ILdArg 0, IVolatile (ILdFld ghcArrayLen), IRet ]
  -- See Note [Small Array Shrink and Compare-Exchange].
  , mkMethod "Shrink" TVoid
      [("arr", TClass ghcArrayRef), ("n", TInt32)] True
      [ ILdArg 1, ILdArg 0, IVolatile (ILdFld ghcArrayLen)
      , IBge (Label "arrshrink$done")
      , ILdArg 0, ILdArg 1, IVolatile (IStFld ghcArrayLen)
      , ILabel (Label "arrshrink$done"), IRet
      ]
  , mkStaticLocals "CompareExchange" TObject
      [ ("arr", TClass ghcArrayRef), ("i", TInt64)
      , ("expected", TObject), ("value", TObject) ]
      [CilLocal TObject False]
      [ ILdArg 0, IVolatile (ILdFld ghcArrayArr)
      , ILdArg 1, IConv ConvI4, ILdElem ElemRef, IStLoc 0
      , ILdLoc 0, ILdArg 2, ICeq, IBrFalse (Label "arrcmpx$skip")
      , ILdArg 0, IVolatile (ILdFld ghcArrayArr)
      , ILdArg 1, IConv ConvI4, ILdArg 3, IStElem ElemRef
      , ILabel (Label "arrcmpx$skip")
      , ILdLoc 0, IRet
      ]
  , mkMethod "Get" TObject
      [("arr", TClass ghcArrayRef), ("i", TInt64)] True
      [ ILdArg 0, IVolatile (ILdFld ghcArrayArr)
      , ILdArg 1, IConv ConvI4, ILdElem ElemRef
      , IRet
      ]
  , mkMethod "Set" TVoid
      [("arr", TClass ghcArrayRef), ("i", TInt64), ("v", TObject)] True
      [ ILdArg 0, IVolatile (ILdFld ghcArrayArr)
      , ILdArg 1, IConv ConvI4, ILdArg 2
      , IStElem ElemRef, IRet
      ]
  , mkStaticLocals "Copy" TVoid
      [ ("src", TClass ghcArrayRef), ("srcOff", TInt64)
      , ("dst", TClass ghcArrayRef), ("dstOff", TInt64)
      , ("n", TInt64)
      ] [CilLocal TInt64 False]
      [ ILdcI8 0, IStLoc 0
      , ILabel (Label "arrcopy$loop")
      , ILdLoc 0, ILdArg 4, IBge (Label "arrcopy$done")
      , ILdArg 2, ILdArg 3, ILdLoc 0, IAdd
      , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd
      , ICall (CallSite ghcArrayRef "Get" False []
          TObject [TClass ghcArrayRef, TInt64])
      , ICall (CallSite ghcArrayRef "Set" False []
          TVoid [TClass ghcArrayRef, TInt64, TObject])
      , ILdLoc 0, ILdcI8 1, IAdd, IStLoc 0
      , IBr (Label "arrcopy$loop")
      , ILabel (Label "arrcopy$done"), IRet
      ]
  , mkStaticLocals "Freeze" (TClass ghcArrayRef)
      [("arr", TClass ghcArrayRef)]
      [CilLocal (TClass ghcArrayRef) False, CilLocal TInt32 False]
      [ ILdArg 0, IVolatile (ILdFld ghcArrayLen), IStLoc 1
      , ILdLoc 1, ILdNull
      , ICall (CallSite ghcArrayRef "New" False []
          (TClass ghcArrayRef) [TInt32, TObject])
      , IStLoc 0
      , ILdArg 0, ILdcI8 0, ILdLoc 0, ILdcI8 0
      , ILdLoc 1, IConv ConvI8
      , ICall (CallSite ghcArrayRef "Copy" False [] TVoid
          [TClass ghcArrayRef, TInt64, TClass ghcArrayRef, TInt64, TInt64])
      , ILdLoc 0, IRet
      ]
  -- | Slice clone for @cloneArray#@\/@cloneMutableArray#@\/
  -- @freezeArray#@ (all @(src, off, len)@ in GHC 9.14): a fresh
  -- array of @len@ nulls filled by 'Copy' from the source slice.
  -- A negative or oversized slice faults in 'Copy'/'New' on a real
  -- host (native GHC leaves it undefined), never silently wraps.
  , mkStaticLocals "Clone" (TClass ghcArrayRef)
      [("src", TClass ghcArrayRef), ("off", TInt64), ("n", TInt64)]
      [CilLocal (TClass ghcArrayRef) False]
      [ ILdArg 2, IConv ConvI4, ILdNull
      , ICall (CallSite ghcArrayRef "New" False []
          (TClass ghcArrayRef) [TInt32, TObject])
      , IStLoc 0
      , ILdArg 0, ILdArg 1, ILdLoc 0, ILdcI8 0, ILdArg 2
      , ICall (CallSite ghcArrayRef "Copy" False [] TVoid
          [TClass ghcArrayRef, TInt64, TClass ghcArrayRef, TInt64, TInt64])
      , ILdLoc 0, IRet
      ]
  ]

-- | Attach explicit locals to a method built by 'mkMethod'.
withLocals :: CilMethod -> [CilLocal] -> CilMethod
withLocals m ls = m { metLocals = ls }

-- ------------------------------------------------------------- GhcTVar

ghcTVarRef :: CilTypeRef
ghcTVarRef = rtsRef "GhcTVar"

-- | @TVar#@ identity token. Committed values and tentative
-- transaction writes both live in the differential oracle's
-- transaction log ('CilSimOracle.nativeRtsCall' @Stm*@ keyed by token
-- identity), never in managed fields, so a rolled-back @retry#@
-- never touches committed state and @volatile.@ has no CIL store to
-- prefix here (the barrier story for STM is the oracle's sequential
-- log semantics, documented with the STM kernel).
ghcTVarDef :: CilTypeDef
ghcTVarDef = mkClass "GhcTVar" True False
  [ CilField "tag" TInt32 False True True ]
  [ mkMethod ".ctor" TVoid [] False (baseCtorCall ++
      [ ILdArg 0, ILdcI4 0
      , IStFld (FieldRefSite ghcTVarRef "tag" TInt32)
      , IRet
      ])
  , mkMethod "StmTVarNew" (TClass ghcTVarRef) [("val", TObject)] True nativeThrow
  , mkMethod "StmTVarRead" TObject
      [("txn", TObject), ("tv", TClass ghcTVarRef)] True nativeThrow
  , mkMethod "StmTVarReadGlobal" TObject [("tv", TClass ghcTVarRef)]
      True nativeThrow
  , mkMethod "StmTVarWrite" TVoid
      [("tv", TClass ghcTVarRef), ("newVal", TObject)] True nativeThrow
  ]

-- | Software-transactional-memory transaction token. @StmTxnBegin@
-- installs the token as current (nesting shares the outer token's
-- log scope only through the oracle's explicit stack, documented
-- with the kernel); @StmTxnCommit@ flushes tentative writes to the
-- committed map; @StmTxnDiscard@ drops them (the @retry#@\/
-- @catchRetry#@ rollback); @StmTxnRetry@ flags the transaction and
-- mints the @HsExn@ tag-@1@ carrier. All bodies are native in the
-- oracle and throw the sentinel under direct execution.
stmTxnRef :: CilTypeRef
stmTxnRef = rtsRef "StmTxn"

stmTxnDef :: CilTypeDef
stmTxnDef = mkClass "StmTxn" True False
  [ CilField "tag" TInt32 False True True ]
  [ mkMethod ".ctor" TVoid [] False (baseCtorCall ++
      [ ILdArg 0, ILdcI4 0
      , IStFld (FieldRefSite stmTxnRef "tag" TInt32)
      , IRet
      ])
  , mkMethod "StmTxnNew" (TClass stmTxnRef) [] True nativeThrow
  , mkMethod "StmTxnBegin" TVoid [("txn", TClass stmTxnRef)] True nativeThrow
  , mkMethod "StmTxnCommit" TVoid [("txn", TClass stmTxnRef)]
      True nativeThrow
  , mkMethod "StmTxnDiscard" TVoid [("txn", TClass stmTxnRef)]
      True nativeThrow
  , mkMethod "StmTxnEnd" TVoid [] True nativeThrow
  , mkMethod "StmTxnRetry" TObject [("txn", TClass stmTxnRef)]
      True nativeThrow
  -- | The ambient transaction for @retry#@: the RTS hands back the
  -- current open transaction, beginning a fresh one when idle. Native
  -- in the oracle (explicit transaction-log stack in @RtsState@);
  -- throws the sentinel under direct execution.
  , mkMethod "StmTxnCurrent" (TClass stmTxnRef) [] True nativeThrow
  ]

-- ----------------------------------------------------------- GhcBigNat

ghcBigNatRef :: CilTypeRef
ghcBigNatRef = rtsRef "GhcBigNat"

-- | @[System.Runtime.Numerics]System.Numerics.BigInteger@: the
-- framework arbitrary-precision value type backing live carriers
-- (see Note [Live BigNat carriers]).
bigIntegerRef :: CilTypeRef
bigIntegerRef =
  net10Ref "System.Runtime.Numerics" "System.Numerics" "BigInteger"

-- | The carrier payload field (see Note [Live BigNat carriers]).
-- Mutable (set once outside @.ctor@): the writer refuses duplicate
-- method names, so no value-taking @.ctor@ overload may exist.
bigIntegerVal :: FieldRefSite
bigIntegerVal = FieldRefSite ghcBigNatRef "val" (TValueType bigIntegerRef)

-- | Fresh-carrier construction site (see Note [Live BigNat carriers]).
biCtorSite :: CallSite
biCtorSite = CallSite ghcBigNatRef ".ctor" True [] TVoid []

-- | @BigInteger.op_Implicit(int64) -> BigInteger@.
biFromI8Site :: CallSite
biFromI8Site = CallSite bigIntegerRef "op_Implicit" False []
  (TValueType bigIntegerRef) [TInt64]

-- | @BigInteger.op_Explicit(BigInteger) -> int64@.
biToI8Site :: CallSite
biToI8Site = CallSite bigIntegerRef "op_Explicit" False []
  TInt64 [TValueType bigIntegerRef]

-- | @BigInteger.op_Explicit(BigInteger) -> double@.
biToF8Site :: CallSite
biToF8Site = CallSite bigIntegerRef "op_Explicit" False []
  TFloat64 [TValueType bigIntegerRef]

-- | @BigInteger.Add\/Subtract\/Multiply\/Divide\/Remainder\/@
-- @GreatestCommonDivisor\/ModPow\/Compare\/@
-- @op_BitwiseAnd\/op_BitwiseOr\/op_BitwiseXor@
-- @(BigInteger, BigInteger) -> BigInteger@ (``Compare`` returns
-- @int32@; ``ModPow`` takes a third modulus carrier).
biAddSite, biSubSite, biMulSite, biDivSite, biRemSite, biGcdSite,
  biCmpSite, biAndSite, biOrSite, biXorSite :: CallSite
biAddSite = biBinSite "Add"
biSubSite = biBinSite "Subtract"
biMulSite = biBinSite "Multiply"
biDivSite = biBinSite "Divide"
biRemSite = biBinSite "Remainder"
biGcdSite = biBinSite "GreatestCommonDivisor"
biCmpSite = CallSite bigIntegerRef "Compare" False [] TInt32
  [TValueType bigIntegerRef, TValueType bigIntegerRef]
biAndSite = biBinSite "op_BitwiseAnd"
biOrSite = biBinSite "op_BitwiseOr"
biXorSite = biBinSite "op_BitwiseXor"

-- | One @(BigInteger, BigInteger) -> BigInteger@ framework site.
biBinSite :: String -> CallSite
biBinSite name = CallSite bigIntegerRef name False []
  (TValueType bigIntegerRef) [TValueType bigIntegerRef, TValueType bigIntegerRef]

-- | @BigInteger.ModPow(BigInteger, BigInteger, BigInteger)@.
biPowModSite :: CallSite
biPowModSite = CallSite bigIntegerRef "ModPow" False []
  (TValueType bigIntegerRef)
  [TValueType bigIntegerRef, TValueType bigIntegerRef, TValueType bigIntegerRef]

-- | @BigInteger.op_LeftShift\/op_RightShift(BigInteger, int32)@.
biShlSite, biShrSite :: CallSite
biShlSite = biShiftSite "op_LeftShift"
biShrSite = biShiftSite "op_RightShift"

-- | One @(BigInteger, int32) -> BigInteger@ framework site.
biShiftSite :: String -> CallSite
biShiftSite name = CallSite bigIntegerRef name False []
  (TValueType bigIntegerRef) [TValueType bigIntegerRef, TInt32]

-- | Binary 'BigInteger' operation over the two carrier arguments,
-- wrapped into a fresh carrier (see Note [Live BigNat carriers]).
-- Local 0 is the value temp; local 1 the fresh carrier.
biBinop :: String -> CallSite -> CilMethod
biBinop name opSite =
  (mkMethod name (TClass ghcBigNatRef)
    [("a", TClass ghcBigNatRef), ("b", TClass ghcBigNatRef)] True
    [ ILdArg 0, ILdFld bigIntegerVal
    , ILdArg 1, ILdFld bigIntegerVal
    , ICall opSite, IStLoc 0
    , INewObj biCtorSite, IDup, IStLoc 1
    , ILdLoc 0, IStFld bigIntegerVal, ILdLoc 1, IRet
    ])
  { metLocals =
      [CilLocal (TValueType bigIntegerRef) False, CilLocal TObject False]
  }

-- Note [Live BigNat carriers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Arbitrary-precision @BigNat@\/@Integer@ carriers execute natively
-- on .NET 10 (see 'lowerIntegerBinOp' and the boxed-'Integer'
-- builtins): every carrier wraps a framework
-- 'System.Numerics.BigInteger' value (the 'val' field), and every
-- 'BigNat*' method the lowerer can emit is a verifiable static
-- 'BigInteger' call. 'BigInteger' arithmetic is bit-exact with the
-- oracle's Haskell-'Integer' model ('CilSimOracle.nativeRtsCall',
-- which still intercepts these methods under interpretation), so
-- direct execution and simulation agree on every input, and
-- 'ilverify' accepts every body. Method names start uppercase,
-- which Haskell source binders can never produce, so the oracle's
-- by-name dispatch cannot collide with guest code.
--
-- The 'val' field is mutable (written once per fresh carrier,
-- outside @.ctor@): the writer refuses duplicate method names, so
-- no value-taking @.ctor@ overload may exist. Carriers are
-- method-local temporaries consumed by the calling unbox\/rebox
-- sequence on the same thread, so no cross-thread publication rule
-- applies beyond the ordinary call chain.
--
-- 'BigNatDivMod' floors like Haskell 'divMod': the truncated
-- 'Divide'\/'Remainder' pair is adjusted by one divisor step when
-- the remainder is nonzero and its sign disagrees with the
-- divisor's (compared through 'Compare' against a zero carrier, so
-- no instance method or managed pointer ever appears). Division by
-- zero throws the framework 'DivideByZeroException' (fail closed,
-- matching the native raise). Shift counts narrow from @int64@ to
-- @int32@: the lowerer only emits small non-negative counts, and a
-- wild count dies loudly on both sides rather than computing.
--
-- 'BigNatParse' and 'BigNatShow' keep the native-stub sentinel: no
-- lowered caller emits them (the parse callsite was removed; guest
-- code renders through the decimal lanes that need no primop), so
-- executing one is a loud internal error, never a silent wrong
-- answer.
ghcBigNatDef :: CilTypeDef
ghcBigNatDef = mkClass "GhcBigNat" True False
  [ CilField "tag" TInt32 False True True
  , CilField "val" (TValueType bigIntegerRef) False True False
  ]
  [ mkMethod ".ctor" TVoid [] False (baseCtorCall ++
      [ ILdArg 0, ILdcI4 0, IStFld (FieldRefSite ghcBigNatRef "tag" TInt32)
      , IRet
      ])
  , (mkMethod "BigNatFromInt64" (TClass ghcBigNatRef) [("x", TInt64)]
      True
      [ ILdArg 0, ICall biFromI8Site, IStLoc 0
      , INewObj biCtorSite, IDup, IStLoc 1
      , ILdLoc 0, IStFld bigIntegerVal, ILdLoc 1, IRet
      ])
    { metLocals =
        [CilLocal (TValueType bigIntegerRef) False, CilLocal TObject False]
    }
  , mkMethod "BigNatParse" (TClass ghcBigNatRef) [("s", TString)]
      True nativeThrow
  , biBinop "BigNatAdd" biAddSite
  , biBinop "BigNatSub" biSubSite
  , biBinop "BigNatMul" biMulSite
  , biBinop "BigNatQuot" biDivSite
  , biBinop "BigNatRem" biRemSite
  , biBinop "BigNatGcd" biGcdSite
  , (mkMethod "BigNatPowMod" (TClass ghcBigNatRef)
      [ ("a", TClass ghcBigNatRef), ("b", TClass ghcBigNatRef)
      , ("m", TClass ghcBigNatRef) ]
      True
      [ ILdArg 0, ILdFld bigIntegerVal
      , ILdArg 1, ILdFld bigIntegerVal
      , ILdArg 2, ILdFld bigIntegerVal
      , ICall biPowModSite, IStLoc 0
      , INewObj biCtorSite, IDup, IStLoc 1
      , ILdLoc 0, IStFld bigIntegerVal, ILdLoc 1, IRet
      ])
    { metLocals =
        [CilLocal (TValueType bigIntegerRef) False, CilLocal TObject False]
    }
  , mkMethod "BigNatCmp" TInt32
      [("a", TClass ghcBigNatRef), ("b", TClass ghcBigNatRef)]
      True
      [ ILdArg 0, ILdFld bigIntegerVal
      , ILdArg 1, ILdFld bigIntegerVal
      , ICall biCmpSite, IRet
      ]
  , mkMethod "BigNatShow" TString [("a", TClass ghcBigNatRef)]
      True nativeThrow
  , mkMethod "BigNatToInt64" TInt64 [("a", TClass ghcBigNatRef)]
      True
      [ ILdArg 0, ILdFld bigIntegerVal, ICall biToI8Site, IRet ]
  , biPairOp "BigNatQuotRem" False
  , biPairOp "BigNatDivMod" True
  , biShiftOp "BigNatShiftL" biShlSite
  , biShiftOp "BigNatShiftR" biShrSite
  , biBinop "BigNatAnd" biAndSite
  , biBinop "BigNatOr" biOrSite
  , biBinop "BigNatXor" biXorSite
  , mkMethod "BigNatToDouble" TFloat64 [("a", TClass ghcBigNatRef)]
      True
      [ ILdArg 0, ILdFld bigIntegerVal, ICall biToF8Site, IRet ]
  ]

-- | Carrier shift over the @int64@ count lane (see Note [Live BigNat
-- carriers]). Local 0 is the value temp; local 1 the fresh carrier.
biShiftOp :: String -> CallSite -> CilMethod
biShiftOp name opSite =
  (mkMethod name (TClass ghcBigNatRef)
    [("a", TClass ghcBigNatRef), ("n", TInt64)] True
    [ ILdArg 0, ILdFld bigIntegerVal
    , ILdArg 1, IConv ConvI4
    , ICall opSite, IStLoc 0
    , INewObj biCtorSite, IDup, IStLoc 1
    , ILdLoc 0, IStFld bigIntegerVal, ILdLoc 1, IRet
    ])
  { metLocals =
      [CilLocal (TValueType bigIntegerRef) False, CilLocal TObject False]
  }

-- | Wrap the 'BigInteger' in value-temp @t@ into a fresh carrier,
-- leaving the carrier on the stack (see Note [Live BigNat
-- carriers]). Local 0 is the fresh carrier.
biWrapTemp :: Word32 -> [CilInstr]
biWrapTemp t =
  [ INewObj biCtorSite, IDup, IStLoc 0
  , ILdLoc t, IStFld bigIntegerVal, ILdLoc 0
  ]

-- | Carrier pair operation returning the shared two-object
-- 'ValueTuple2' carrier the lowerer projects with @$unboxed@-pair
-- casing (see Note [Live BigNat carriers]). The flooring flag
-- selects truncated 'QuotRem' versus floored 'DivMod' adjustment.
-- Locals: 0 the fresh carrier, 1\/2 the unwrapped inputs, 3\/4 the
-- raw pair, 5 the wrap temp.
biPairOp :: String -> Bool -> CilMethod
biPairOp name flooring =
  (mkMethod name (TClass valueTuple2Ref)
    [("a", TClass ghcBigNatRef), ("b", TClass ghcBigNatRef)] True
    ( [ ILdArg 0, ILdFld bigIntegerVal, IStLoc 1
      , ILdArg 1, ILdFld bigIntegerVal, IStLoc 2
      , ILdLoc 1, ILdLoc 2, ICall biDivSite, IStLoc 3
      , ILdLoc 1, ILdLoc 2, ICall biRemSite, IStLoc 4
      ]
      ++ (if flooring then floorAdjust else [])
      ++ [ ILdLoc 3, IStLoc 5
         ]
      ++ biWrapTemp 5
      ++ [ ILdLoc 4, IStLoc 5
         ]
      ++ biWrapTemp 5
      ++ [ INewObj valueTuple2Ctor, IRet ]
    ))
  { metLocals =
      [ CilLocal TObject False
      , CilLocal (TValueType bigIntegerRef) False
      , CilLocal (TValueType bigIntegerRef) False
      , CilLocal (TValueType bigIntegerRef) False
      , CilLocal (TValueType bigIntegerRef) False
      , CilLocal (TValueType bigIntegerRef) False
      ]
  }
  where
    -- | Floor the truncated pair when the remainder is nonzero and
    -- its sign disagrees with the divisor's (see Note [Live BigNat
    -- carriers]).
    floorAdjust :: [CilInstr]
    floorAdjust =
      [ ILdLoc 4, ILdcI8 0, ICall biFromI8Site, ICall biCmpSite
      , ILdcI4 0, ICeq, IBrTrue (Label "divmod$done")
      , ILdLoc 4, ILdcI8 0, ICall biFromI8Site, ICall biCmpSite
      , ILdLoc 2, ILdcI8 0, ICall biFromI8Site, ICall biCmpSite
      , ICeq, IBrTrue (Label "divmod$done")
      , ILdLoc 3, ILdcI8 1, ICall biFromI8Site, ICall biSubSite
      , IStLoc 3
      , ILdLoc 4, ILdLoc 2, ICall biAddSite, IStLoc 4
      , ILabel (Label "divmod$done")
      ]

-- ------------------------------------------------------------- GhcAddr

ghcAddrRef :: CilTypeRef
ghcAddrRef = rtsRef "GhcAddr"

ghcAddrArr :: FieldRefSite
ghcAddrArr = FieldRefSite ghcAddrRef "arr" (TClass byteArrayRef)

ghcAddrOff :: FieldRefSite
ghcAddrOff = FieldRefSite ghcAddrRef "off" TInt64

-- | @Addr#@ as @(array, byte-offset)@ (Phase 2B). Interior addresses
-- stay inside their owning @GhcByteArray@, so every @*OffAddr#@
-- primop lowers to ordinary @GhcByteArray@ word\/byte\/object lanes;
-- raw machine addresses from @int2Addr#@ carry a null array (never
-- dereferenceable, matching the sandbox rule that generated programs
-- get no ambient address space). All lanes are @volatile.@ at the
-- CIL level for the shared-publication rule.
ghcAddrDef :: CilTypeDef
ghcAddrDef = mkClass "GhcAddr" True False
  [ CilField "arr" (TClass byteArrayRef) False True False
  , CilField "off" TInt64 False True False
  ]
  [ mkMethod ".ctor" TVoid
      [("arr", TClass byteArrayRef), ("off", TInt64)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IVolatile (IStFld ghcAddrArr)
        , ILdArg 0, ILdArg 2, IConv ConvI8
        , IVolatile (IStFld ghcAddrOff)
        , IRet
        ])
  , mkMethod "New" (TClass ghcAddrRef)
      [("arr", TClass byteArrayRef), ("off", TInt64)] True
      [ ILdArg 0, ILdArg 1
      , INewObj (CallSite ghcAddrRef ".ctor" True []
          TVoid [TClass byteArrayRef, TInt64])
      , IRet
      ]
  , mkMethod "ArrOf" (TClass byteArrayRef) [("addr", TClass ghcAddrRef)]
      True
      [ ILdArg 0, IVolatile (ILdFld ghcAddrArr), IRet ]
  , mkMethod "OffOf" TInt64 [("addr", TClass ghcAddrRef)] True
      [ ILdArg 0, IVolatile (ILdFld ghcAddrOff), IRet ]
  ]

-- --------------------------------------------------------------- HsExn

hsExnRef :: CilTypeRef
hsExnRef = rtsRef "HsExn"

hsExnTag :: FieldRefSite
hsExnTag = FieldRefSite hsExnRef "tag" TInt32

hsExnPayload :: FieldRefSite
hsExnPayload = FieldRefSite hsExnRef "payload" TObject

-- | Value-level exception carrier for the explicit Haskell stack
-- (@INV-STACK-001..002@: no CIL SEH is ever emitted). @tag@ @0@ is a
-- synchronous Haskell exception (@raise#@\/@raiseIO#@ and the
-- @raiseOverflow#@ family), @1@ is an STM @retry#@ request, @2@ is an
-- asynchronous @throwTo#@ delivery. @catch#@\/@catchRetry#@ inspect
-- the carrier with @IsExn@ and resume with the payload; there is no
-- stack unwinding because the Haskell stack is data.
hsExnDef :: CilTypeDef
hsExnDef = mkClass "HsExn" True False
  [ CilField "tag" TInt32 False True True
  , CilField "payload" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid [("tag", TInt32), ("payload", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld hsExnTag
        , ILdArg 0, ILdArg 2, IStFld hsExnPayload
        , IRet
        ])
  -- | Mint a tag-@0@ synchronous carrier. The oracle records the
  -- token in its carrier set ('CilSimOracle.nativeRtsCall'), so
  -- @HsExnIsExn@ stays exact (the oracle's @isinst@ is identity and
  -- cannot test family membership, and @brfalse@ cannot branch on a
  -- reference). Under direct execution every 'HsExn' instance is
  -- minted here (no emitted code news 'HsExn' directly), so the
  -- 'isinst' family test below agrees exactly with the oracle set.
  , mkMethod "HsExnNew" (TClass hsExnRef) [("payload", TObject)]
      True
      [ ILdcI4 0, ILdArg 0
      , INewObj (CallSite hsExnRef ".ctor" True [] TVoid [TInt32, TObject])
      , IRet
      ]
  -- | @1@ for minted carriers, @0@ otherwise (null included).
  , mkMethod "HsExnIsExn" TInt32 [("val", TObject)] True
      [ ILdArg 0, IIsInst (TClass hsExnRef), ILdNull, ICgtUn, IRet ]
  -- | The carrier tag; a non-carrier fails closed ('castclass'
  -- throws) instead of returning a bogus tag.
  , mkMethod "HsExnTagOf" TInt32 [("val", TObject)] True
      [ ILdArg 0, ICastClass (TClass hsExnRef), ILdFld hsExnTag, IRet ]
  -- | The carrier payload; a non-carrier fails closed as above.
  , mkMethod "HsExnPayloadOf" TObject [("val", TObject)] True
      [ ILdArg 0, ICastClass (TClass hsExnRef), ILdFld hsExnPayload
      , IRet
      ]
  ]

-- -------------------------------------------------------------- HsWeak

hsWeakRef :: CilTypeRef
hsWeakRef = rtsRef "HsWeak"

hsWeakKey :: FieldRefSite
hsWeakKey = FieldRefSite hsWeakRef "key" TObject

hsWeakTarget :: FieldRefSite
hsWeakTarget = FieldRefSite hsWeakRef "target" TObject

hsWeakAlive :: FieldRefSite
hsWeakAlive = FieldRefSite hsWeakRef "alive" TInt32

hsWeakFinalizer :: FieldRefSite
hsWeakFinalizer = FieldRefSite hsWeakRef "finalizer" TObject

-- | Haskell @Weak#@ (@MakeHaskellWeak@, @INV-HEAP-003@). Reachability
-- is an ordinary object edge (@target@): the model keeps the target
-- alive exactly while the weak is alive, and Haskell finalizer
-- scheduling stays RTS-owned — @Die@ runs first, then the lowerer
-- invokes the finalizer @Pap@ explicitly, never on a CLR finalizer
-- thread. @DependentHandle@ is the future CoreCLR carrier for this
-- edge; the object-graph shape is already handle-shaped (@key@ plus
-- @target@ plus explicit liveness) so the swap is mechanical. The
-- @key@ lane carries the @mkWeak#@ key object (GHC's weak identity);
-- it rides @volatile.@ publication with @target@.
hsWeakDef :: CilTypeDef
hsWeakDef = mkClass "HsWeak" True False
  [ CilField "key" TObject False True False
  , CilField "target" TObject False True False
  , CilField "alive" TInt32 False True False
  , CilField "finalizer" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid
      [("key", TObject), ("target", TObject), ("finalizer", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IVolatile (IStFld hsWeakKey)
        , ILdArg 0, ILdArg 2, IVolatile (IStFld hsWeakTarget)
        , ILdArg 0, ILdcI4 1, IVolatile (IStFld hsWeakAlive)
        , ILdArg 0, ILdArg 3, IStFld hsWeakFinalizer
        , IRet
        ])
  -- | @deRefWeak#@: the @(target-or-null, alive-flag)@ pair over the
  -- shared two-object @ValueTuple2@ carrier (projected with
  -- @$unboxed@-pair casing). Real verifiable CIL: the alive check
  -- branches, the flag boxes canonically (@Int64@, matching the
  -- lowerer's unboxing), and both lanes publish under @volatile.@
  -- (shared-publication rule).
  , mkMethod "DeRefPair" (TClass valueTuple2Ref)
      [("weak", TClass hsWeakRef)] True
      [ ILdArg 0, IVolatile (ILdFld hsWeakAlive)
      , IBrFalse (Label "derefPair$dead")
      , ILdArg 0, IVolatile (ILdFld hsWeakTarget)
      , ILdArg 0, IVolatile (ILdFld hsWeakAlive)
      , IConv ConvI8, IBox TInt64
      , INewObj valueTuple2Ctor, IRet
      , ILabel (Label "derefPair$dead")
      , ILdNull
      , ILdcI4 0, IConv ConvI8, IBox TInt64
      , INewObj valueTuple2Ctor, IRet
      ]
  -- | @deRefWeak#@ single-lane projection: the target while alive,
  -- else null.
  , mkStaticLocals "DeRef" TObject [("weak", TClass hsWeakRef)]
      [CilLocal TObject False]
      [ ILdArg 0, IVolatile (ILdFld hsWeakAlive)
      , IBrFalse (Label "deref$dead")
      , ILdArg 0, IVolatile (ILdFld hsWeakTarget), IStLoc 0
      , ILdLoc 0, IRet
      , ILabel (Label "deref$dead"), ILdNull, IRet
      ]
  -- | Kill the weak without running the finalizer (@mkWeak#@ teardown
  -- and @addCFinalizerToWeak#@ paths use the lowerer's explicit
  -- finalizer invocation instead).
  , mkMethod "Die" TVoid [("weak", TClass hsWeakRef)] True
      [ ILdArg 0, ILdcI4 0, IVolatile (IStFld hsWeakAlive), IRet ]
  ]

-- -------------------------------------------------------- HsGcHandle

hsGcHandleRef :: CilTypeRef
hsGcHandleRef = rtsRef "HsGcHandle"

hsGcHandleTarget :: FieldRefSite
hsGcHandleTarget = FieldRefSite hsGcHandleRef "target" TObject

hsGcHandlePinned :: FieldRefSite
hsGcHandlePinned = FieldRefSite hsGcHandleRef "pinned" TInt32

hsGcHandleFreed :: FieldRefSite
hsGcHandleFreed = FieldRefSite hsGcHandleRef "freed" TInt32

hsGcHandleCtor :: CallSite
hsGcHandleCtor = CallSite hsGcHandleRef ".ctor" True [] TVoid
  [TObject, TInt32]

-- | FFI root handle: the handle-shaped carrier for a registered GC
-- root (@INV-FFI-002@; @ClrFfiLowering@ pinning lifetimes). The
-- @target@ lane is the root edge, published under @volatile.@ like
-- @HsWeak.target@; @pinned@ records the requested pinning class;
-- @Free@ atomically (single-capability) flips @freed@ and drops the
-- root edge, after which @TargetOf@ reads null. No mscorlib
-- @GCHandle@ struct is carried: like @DependentHandle@ for
-- @HsWeak@, the object-graph shape is already handle-shaped, so the
-- swap stays mechanical.
hsGcHandleDef :: CilTypeDef
hsGcHandleDef = mkClass "HsGcHandle" True False
  [ CilField "target" TObject False True False
  , CilField "pinned" TInt32 False True False
  , CilField "freed" TInt32 False True False
  ]
  [ mkMethod ".ctor" TVoid
      [("target", TObject), ("pinned", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IVolatile (IStFld hsGcHandleTarget)
        , ILdArg 0, ILdArg 2, IVolatile (IStFld hsGcHandlePinned)
        , ILdArg 0, ILdcI4 0, IVolatile (IStFld hsGcHandleFreed)
        , IRet
        ])
  , mkMethod "Alloc" (TClass hsGcHandleRef)
      [("target", TObject), ("pinned", TInt32)] True
      [ ILdArg 0, ILdArg 1, INewObj hsGcHandleCtor, IRet ]
  , mkMethod "TargetOf" TObject [("handle", TClass hsGcHandleRef)] True
      [ ILdArg 0, IVolatile (ILdFld hsGcHandleFreed)
      , IBrTrue (Label "gcHandle$freed")
      , ILdArg 0, IVolatile (ILdFld hsGcHandleTarget), IRet
      , ILabel (Label "gcHandle$freed")
      , ILdNull, IRet
      ]
  , mkMethod "Free" TVoid [("handle", TClass hsGcHandleRef)] True
      [ ILdArg 0, ILdcI4 1, IVolatile (IStFld hsGcHandleFreed)
      , ILdArg 0, ILdNull, IVolatile (IStFld hsGcHandleTarget)
      , IRet
      ]
  ]

-- -------------------------------------------------------- HsStablePtr

hsStablePtrRef :: CilTypeRef
hsStablePtrRef = rtsRef "HsStablePtr"

hsStablePtrKey :: FieldRefSite
hsStablePtrKey = FieldRefSite hsStablePtrRef "key" TInt32

-- | @StablePtr#@ as an integer key minted natively
-- ('CilSimOracle.nativeRtsCall' keeps the key-to-value association in
-- @RtsState@; no @.cctor@, no static roots, so the oracle and CoreCLR
-- agree). @eqStablePtr#@ compares keys with @ceq@ in the lowerer. The
-- verifiable bodies throw the sentinel under direct execution.
hsStablePtrDef :: CilTypeDef
hsStablePtrDef = mkClass "HsStablePtr" True False
  [ CilField "key" TInt32 False True True ]
  [ mkMethod ".ctor" TVoid [("key", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld hsStablePtrKey, IRet ])
  , mkMethod "StableNew" (TClass hsStablePtrRef) [("val", TObject)]
      True nativeThrow
  , mkMethod "StableDeRef" TObject [("sp", TClass hsStablePtrRef)]
      True nativeThrow
  , mkMethod "StableFree" TVoid [("sp", TClass hsStablePtrRef)]
      True nativeThrow
  , mkMethod "StableKeyOf" TInt32 [("sp", TClass hsStablePtrRef)]
      True nativeThrow
  ]

-- ------------------------------------------------------------ HsThread

hsThreadRef :: CilTypeRef
hsThreadRef = rtsRef "HsThread"

hsThreadTid :: FieldRefSite
hsThreadTid = FieldRefSite hsThreadRef "tid" TInt32

hsThreadCounter :: FieldRefSite
hsThreadCounter = FieldRefSite hsThreadRef "nextTid" TInt32

hsExnNewSite :: CallSite
hsExnNewSite = CallSite hsExnRef "HsExnNew" False [] (TClass hsExnRef)
  [TObject]

-- | @ThreadId#@ carrier. @Current@ hands out consecutive identifiers
-- from a lazily installed static counter (single-capability exact;
-- @INV-RTS-001@: RTS thread identity is never a CLR managed-thread
-- or virtual-thread identity). @fork#@\/@forkOn#@ lower to @Spawn@
-- plus an immediate unit value: the child action is verified, never
-- scheduled (no scheduler on this tier).
--
-- 'ForkIO2' is the child-thread top handler every 'forkIO'\/'forkOn'
-- threads through @catch#@ (See Note [Concurrency Core Lowering] in
-- 'JstgToCil'): it re-raises the payload as a tag-@0@ 'HsExn' carrier
-- paired with the null state lane, exactly like 'raiseIO#'. The
-- action's update frame was already popped by the time any @catch#@
-- handler runs, so no revert is needed. Single-capability exact: the
-- handler never executes on this tier (children are verified, never
-- scheduled), and a future scheduler replaces this body with the
-- per-thread kill\/report path.
hsThreadDef :: CilTypeDef
hsThreadDef = mkClass "HsThread" True False
  [ CilField "tid" TInt32 False True True
  , CilField "nextTid" TInt32 True True False
  ]
  [ mkMethod ".ctor" TVoid [("tid", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld hsThreadTid, IRet ])
  , mkStaticLocals "Current" (TClass hsThreadRef) []
      [CilLocal TInt32 False]
      [ ILdSFld hsThreadCounter, IStLoc 0
      , ILdLoc 0, ILdcI4 1, IAdd, IStSFld hsThreadCounter
      , ILdLoc 0
      , INewObj (CallSite hsThreadRef ".ctor" True [] TVoid [TInt32])
      , IRet
      ]
  , mkMethod "Spawn" (TClass hsThreadRef) [("action", TObject)] True
      [ ICall (CallSite hsThreadRef "Current" False []
          (TClass hsThreadRef) [])
      , IRet
      ]
  , mkMethod "TidOf" TInt32 [("tid", TClass hsThreadRef)] True
      [ ILdArg 0, ILdFld hsThreadTid, IRet ]
  , mkMethod "ForkIO2" (TClass valueTuple2Ref) [("exn", TObject)] True
      [ ILdNull
      , ILdArg 0, ICall hsExnNewSite
      , INewObj valueTuple2Ctor
      , IRet
      ]
  ]

-- ---------------------------------------------------------- CatchFrame

catchFrameRef :: CilTypeRef
catchFrameRef = rtsRef "CatchFrame"

catchFrameLink :: FieldRefSite
catchFrameLink = FieldRefSite catchFrameRef "link" TObject

-- | Explicit-Haskell-stack catch region marker (@INV-STACK-001..002@).
-- The lowerer pushes one around every @catch#@\/@catchSTM#@\/
-- @catchRetry#@ action and pops it on both the value and the carrier
-- paths, so the frame discipline is data even though delivery itself
-- is value-level. Push\/pop run natively in the oracle (an explicit
-- frame stack in @RtsState@); the verifiable bodies throw the
-- sentinel under direct execution.
catchFrameDef :: CilTypeDef
catchFrameDef = mkClass "CatchFrame" True False
  [ CilField "link" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid [("link", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld catchFrameLink, IRet ])
  , mkMethod "CatchPush" TVoid [] True nativeThrow
  , mkMethod "CatchPop" TVoid [] True nativeThrow
  ]

-- ------------------------------------------------------------ MaskFrame

maskFrameRef :: CilTypeRef
maskFrameRef = rtsRef "MaskFrame"

maskFrameLink :: FieldRefSite
maskFrameLink = FieldRefSite maskFrameRef "link" TObject

-- | Async-exception masking state plus the pending-@throwTo#@ queue
-- (@INV-RTS-002@). @MaskPush@ nests one masking level; @MaskPop@
-- restores and returns the queued delivery (or null): delivery happens
-- at safe points (@catch#@ entry, @MaskPop@ return-value check),
-- never by preemption (@INV-RTS-001@). All state runs natively in the
-- oracle's @RtsState@ (mask depth plus an explicit pending queue);
-- the verifiable bodies throw the sentinel under direct execution.
maskFrameDef :: CilTypeDef
maskFrameDef = mkClass "MaskFrame" True False
  [ CilField "link" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid [("link", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld maskFrameLink, IRet ])
  , mkMethod "MaskDepth" TInt32 [] True nativeThrow
  , mkMethod "MaskPush" TVoid [] True nativeThrow
  , mkMethod "MaskPop" TObject [] True nativeThrow
  , mkMethod "MaskEnqueue" TVoid [("exn", TObject)] True nativeThrow
  ]

-- ---------------------------------------------------------- UpdateFrame

updateFrameRef :: CilTypeRef
updateFrameRef = rtsRef "UpdateFrame"

updateFrameThunk :: FieldRefSite
updateFrameThunk = FieldRefSite updateFrameRef "thunk" TObject

updateFrameLink :: FieldRefSite
updateFrameLink = FieldRefSite updateFrameRef "link" TObject

-- | Explicit-Haskell-stack update marker (@INV-STACK-001..002@). The
-- lowerer pushes one around each forced region that entered a
-- @BLACKHOLE@; a synchronous @raise#@ or an asynchronous @throwTo@
-- delivery reverts the marker's thunk through
-- @Thunk.RevertBlackhole@ instead of deadlocking on the stuck
-- @BLACKHOLE@, so a second force re-evaluates cleanly. The frame
-- stack runs natively in the oracle's @RtsState@ (the oracle cannot
-- branch on object references, so a CIL null-guarded pop is
-- unexecutable there); the verifiable bodies throw the sentinel
-- under direct execution.
updateFrameDef :: CilTypeDef
updateFrameDef = mkClass "UpdateFrame" True False
  [ CilField "thunk" TObject False True True
  , CilField "link" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid [("thunk", TObject), ("link", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld updateFrameThunk
        , ILdArg 0, ILdArg 2, IStFld updateFrameLink
        , IRet
        ])
  , mkMethod "UpdatePush" TVoid [("thunk", TObject)] True nativeThrow
  , mkMethod "UpdatePop" TVoid [] True nativeThrow
  , mkMethod "UpdateRevertCurrent" TVoid [] True nativeThrow
  ]

-- ------------------------------------------------------------ Tier8 B3

-- Note [Tier8 B3 RTS Index]
-- Tier8 adds a total, deterministic query index over the Day-1\/Day-2
-- runtime type census (see Note [B3 Cold-Trimmed Roots] in
-- 'ClrIlcPipeline' for the consumer: the AOT root descriptor roots
-- every @GhcClr.Rts@ closure type, and telemetry sizes the image).
-- 'rtsTypeNamesB8' is the sorted census order (every 'rtsTypeDefs'
-- name exactly once); 'rtsTypeMapB8' is the name-to-definition map
-- behind 'rtsTypeIndexB8' (ascending order) and 'lookupRtsTypeB8'
-- (@O(log n)@ 'Map.lookup' instead of a repeated linear scan, total:
-- unknown names are @Nothing@, never a partial lookup);
-- 'countRtsMethodsB8'\/'countRtsInstrsB8' are single-pass census
-- folds. Every helper is general-purpose and benchmark-agnostic
-- (INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section).

-- | Sorted runtime type names: every 'rtsTypeDefs' name exactly once
-- (see Note [Tier8 B3 RTS Index]).
rtsTypeNamesB8 :: [String]
rtsTypeNamesB8 = sort (map tdName rtsTypeDefs)

-- | Name-to-definition map of the runtime types (see Note [Tier8 B3
-- RTS Index]). Type names are unique by construction (pinned by the
-- triad: the index length equals the definition length).
rtsTypeMapB8 :: Map.Map String CilTypeDef
rtsTypeMapB8 = Map.fromList [(tdName td, td) | td <- rtsTypeDefs]

-- | Name-sorted index of the runtime types in ascending order (see
-- Note [Tier8 B3 RTS Index]): the canonical deterministic order for
-- root-descriptor closure sets.
rtsTypeIndexB8 :: [(String, CilTypeDef)]
rtsTypeIndexB8 = Map.toAscList rtsTypeMapB8

-- | Total lookup of one runtime type by name (see Note [Tier8 B3 RTS
-- Index]): @Just@ the definition, or @Nothing@ for unknown names.
lookupRtsTypeB8 :: String -> Maybe CilTypeDef
lookupRtsTypeB8 name = Map.lookup name rtsTypeMapB8

-- | Single-pass census of runtime methods (see Note [Tier8 B3 RTS
-- Index]).
countRtsMethodsB8 :: Int
countRtsMethodsB8 = sum (map (length . tdMethods) rtsTypeDefs)

-- | Single-pass census of runtime method-body instructions (see Note
-- [Tier8 B3 RTS Index]).
countRtsInstrsB8 :: Int
countRtsInstrsB8 =
  sum [length (metBody m) | td <- rtsTypeDefs, m <- tdMethods td]

-- ------------------------------------------------------------ B3 live driver
--
-- One strict census triple over the runtime types: a single strict
-- pass accumulates the type, method, and instruction counts together
-- (the legacy tallies traverse the census once per metric), with the
-- same arithmetic on every definition
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil').

-- | Single-pass census triple @(types, methods, instrs)@ over
-- 'rtsTypeDefs' (see Note [B3 CLR Live Driver Perf] in
-- 'JstgToCil').
rtsCensusB3 :: (Int, Int, Int)
rtsCensusB3 = goCensus (0, 0, 0) rtsTypeDefs
  where
    step :: (Int, Int, Int) -> CilTypeDef -> (Int, Int, Int)
    step (nt, nm, ni) td =
      let ms = tdMethods td
          nm' = nm + length ms
          ni' = ni + sum (map (length . metBody) ms)
      in nm' `seq` ni' `seq` (nt + 1, nm', ni')
    -- | Total strict census loop replacing the former 'Data.List.foldl''
    -- site; identical triple on every input.
    goCensus :: (Int, Int, Int) -> [CilTypeDef] -> (Int, Int, Int)
    goCensus acc [] = acc
    goCensus acc (td : rest) =
      let acc' = step acc td
      in acc' `seq` goCensus acc' rest

-- | Single-pass census of runtime methods (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly 'countRtsMethodsB8'.
countRtsMethodsB3 :: Int
countRtsMethodsB3 = case rtsCensusB3 of (_, nm, _) -> nm

-- | Single-pass census of runtime method-body instructions (see Note
-- [B3 CLR Live Driver Perf] in 'JstgToCil'): exactly
-- 'countRtsInstrsB8'.
countRtsInstrsB3 :: Int
countRtsInstrsB3 = case rtsCensusB3 of (_, _, ni) -> ni
