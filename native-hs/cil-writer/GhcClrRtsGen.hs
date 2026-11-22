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
  ) where

import CilAst
  ( CallSite (..)
  , CilField (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , IndKind (..)
  , mscorlibRef
  , sysInterlocked
  , sysObject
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
  ]

-- ------------------------------------------------------------ helpers

-- | Local reference to a runtime type defined in this assembly.
rtsRef :: String -> CilTypeRef
rtsRef name = CilTypeRef Nothing rtsAssemblyName name

-- | @[mscorlib]System.Exception@ (framework base for 'BounceException').
sysException :: CilTypeRef
sysException = mscorlibRef "System" "Exception"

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
  CilMethod name ret params isStatic True False True [] Nothing body

-- | Build a sealed (or abstract) public class extending
-- @System.Object@ with no fields beyond those given.
mkClass :: String -> Bool -> Bool -> [CilField] -> [CilMethod] -> CilTypeDef
mkClass name sealed abstract fields methods =
  CilTypeDef rtsAssemblyName name True sealed abstract sysObject fields methods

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
      [ ILdArg 0, ILdFldA conTmcR2R1, ILdArg 1, IStInd IndRef, IRet ]
  ]

-- -------------------------------------------------------------- Thunk

thunkRef :: CilTypeRef
thunkRef = rtsRef "Thunk"

thunkState :: FieldRefSite
thunkState = FieldRefSite thunkRef "_stateOrPayload" TObject

thunkUneval :: FieldRefSite
thunkUneval = FieldRefSite thunkRef "UNEVAL" TObject

-- | @Interlocked.CompareExchange<object>@ claiming site: the winner
-- installs its fiber as the entry owner, losers spin or block.
thunkCasSite :: CallSite
thunkCasSite = CallSite sysInterlocked "CompareExchange" False
  [TObject] TObject [TObject, TObject, TObject]

-- | @Volatile.Read<object>@ snapshot site: acquire-load of the
-- single-word state machine (ARM64 @ldar@ under the hood).
thunkReadSite :: CallSite
thunkReadSite = CallSite sysVolatile "Read" False [TObject] TObject [TObject]

-- | @Volatile.Write<object>@ publish site: release-store of the
-- settled WHNF value (ARM64 @stlr@), so no capability ever observes
-- a half-initialized payload.
thunkWriteSite :: CallSite
thunkWriteSite = CallSite sysVolatile "Write" False
  [TObject] TVoid [TObject, TObject]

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
  ]

-- ---------------------------------------------------------------- Pap

papRef :: CilTypeRef
papRef = rtsRef "Pap"

papShape :: FieldRefSite
papShape = FieldRefSite papRef "ShapeTag" TInt32

-- | Flat partial-application carrier. @ShapeTag@ selects the arity
-- shape; @Apply@ dispatches on it with a single CIL @switch@ jump
-- table (never a virtual lane per shape).
papDef :: CilTypeDef
papDef = mkClass "Pap" True False
  [ CilField "ShapeTag" TInt32 False True True
  , CilField "p0" TObject False True True
  , CilField "p1" TObject False True True
  ]
  [ mkMethod ".ctor" TVoid
      [("tag", TInt32), ("p0", TObject), ("p1", TObject)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld papShape
        , ILdArg 0, ILdArg 2, IStFld (FieldRefSite papRef "p0" TObject)
        , ILdArg 0, ILdArg 3, IStFld (FieldRefSite papRef "p1" TObject)
        , IRet
        ])
  , mkMethod "Apply" TObject [("pap", TObject)] True
      [ ILdArg 0, ICastClass (TClass papRef), ILdFld papShape
      , ISwitch [Label "apply$0", Label "apply$1"]
      , IBr (Label "apply$default")
      , ILabel (Label "apply$0"), ILdArg 0, IBr (Label "apply$end")
      , ILabel (Label "apply$1"), ILdArg 0, IBr (Label "apply$end")
      , ILabel (Label "apply$default"), ILdNull, IBr (Label "apply$end")
      , ILabel (Label "apply$end"), IRet
      ]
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
  [ mkMethod "RunLoop" TVoid [("fiber", TClass fiberRef)] True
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
