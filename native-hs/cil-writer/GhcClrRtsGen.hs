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
--
-- Day-2 additions (@ConData@, @ValueTuple2@, @GhcByteArray@,
-- @GhcMutVar@, @GhcMVar@, @MVarEmptyException@) follow the same
-- discipline: plain verifiable CIL over @object@\/@int64@\/@float64@
-- fields and @object[]@ backing, no managed pointers, no @.cctor@ in
-- guest-visible types. @ByteArray#@ and @MutableByteArray#@ share one
-- runtime type (mutability is a static STG discipline; freezing copies
-- the elements, so a frozen array never observes a later mutation).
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
  , conDataDef
  , valueTuple2Def
  , ghcByteArrayDef
  , ghcMutVarDef
  , ghcMVarDef
  , mvarEmptyExceptionDef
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

-- ----------------------------------------------------------- ConData

conDataRef :: CilTypeRef
conDataRef = rtsRef "ConData"

conDataTag :: FieldRefSite
conDataTag = FieldRefSite conDataRef "tag" TInt32

-- | General algebraic constructor carrier: a GHC info-table tag plus
-- mixed payload lanes (three @int64@, one @float64@, eight @object@).
-- The JSTG constructor table (@field_reps@) decides the lane
-- assignment in field order (integer-like reps fill @x0@..@x2@,
-- @float@\/@double@ fills @d0@, lifted\/boxed\/unlifted\/addr fill
-- @r0@..@r7@); shapes beyond that are refused at lowering time. Eight
-- object lanes cover class-dictionary constructors through @Ord@
-- (eight lifted methods), the widest dictionary in the boot corpus.
-- Only @tag@ is @initonly@; payload lanes are plain fields so the
-- verifier accepts constructor-time stores without interior-pointer
-- machinery.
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
  ]
  [ mkMethod ".ctor" TVoid
      [ ("tag", TInt32), ("x0", TInt64), ("x1", TInt64)
      , ("x2", TInt64), ("d0", TFloat64)
      , ("r0", TObject), ("r1", TObject), ("r2", TObject)
      , ("r3", TObject), ("r4", TObject), ("r5", TObject)
      , ("r6", TObject), ("r7", TObject)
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

-- ------------------------------------------------------ GhcByteArray

byteArrayRef :: CilTypeRef
byteArrayRef = rtsRef "GhcByteArray"

byteArrayBuf :: FieldRefSite
byteArrayBuf = FieldRefSite byteArrayRef "buf" (TSzArray TObject)

byteArrayLen :: FieldRefSite
byteArrayLen = FieldRefSite byteArrayRef "nbytes" TInt32

byteArrayCtor :: CallSite
byteArrayCtor = CallSite byteArrayRef ".ctor" True [] TVoid [TInt32]

-- | Build a static helper method with explicit locals.
mkStaticLocals :: String -> CilType -> [(String, CilType)] -> [CilLocal]
  -> [CilInstr] -> CilMethod
mkStaticLocals name ret params locals body =
  CilMethod name ret params True True False True locals Nothing body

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
ghcByteArrayDef :: CilTypeDef
ghcByteArrayDef = mkClass "GhcByteArray" True False
  [ CilField "buf" (TSzArray TObject) False True False
  , CilField "nbytes" TInt32 False True False
  ]
  [ (mkMethod ".ctor" TVoid [("nbytes", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 1, ILdcI4 7, IAdd, ILdcI4 8, IDiv, INewArr TObject
        , IStLoc 0
        , ILdArg 0, ILdLoc 0, IStFld byteArrayBuf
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
  , mkStaticLocals "Copy" TVoid
      [ ("src", TClass byteArrayRef), ("srcOff", TInt64)
      , ("dst", TClass byteArrayRef), ("dstOff", TInt64)
      , ("n", TInt64)
      ] [CilLocal TInt64 False]
      [ ILdcI8 0, IStLoc 0
      , ILabel (Label "copy$loop")
      , ILdLoc 0, ILdArg 4, IBge (Label "copy$done")
      , ILdArg 2, ILdArg 3, ILdLoc 0, IAdd
      , ILdArg 0, ILdArg 1, ILdLoc 0, IAdd
      , ICall (CallSite byteArrayRef "GetByte" False []
          TInt64 [TClass byteArrayRef, TInt64])
      , ICall (CallSite byteArrayRef "SetByte" False []
          TVoid [TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, ILdcI8 1, IAdd, IStLoc 0
      , IBr (Label "copy$loop")
      , ILabel (Label "copy$done"), IRet
      ]
  , mkStaticLocals "Freeze" (TClass byteArrayRef)
      [("arr", TClass byteArrayRef)] [CilLocal (TClass byteArrayRef) False]
      [ ILdArg 0, ILdFld byteArrayLen
      , ICall (CallSite byteArrayRef "New" False []
          (TClass byteArrayRef) [TInt32])
      , IStLoc 0
      , ILdArg 0, ILdcI8 0, ILdLoc 0, ILdcI8 0
      , ILdArg 0, ILdFld byteArrayLen, IConv ConvI8
      , ICall (CallSite byteArrayRef "Copy" False [] TVoid
          [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64])
      , ILdLoc 0, IRet
      ]
  , mkMethod "Shrink" TVoid
      [("arr", TClass byteArrayRef), ("nbytes", TInt32)] True
      [ ILdArg 1, ILdArg 0, ILdFld byteArrayLen, IBge (Label "shrink$done")
      , ILdArg 0, ILdArg 1, IStFld byteArrayLen
      , ILabel (Label "shrink$done"), IRet
      ]
  ]

-- -------------------------------------------------------- GhcMutVar

mutVarRef :: CilTypeRef
mutVarRef = rtsRef "GhcMutVar"

mutVarCell :: FieldRefSite
mutVarCell = FieldRefSite mutVarRef "cell" TObject

-- | @MutVar#@ cell: a single GC-tracked object slot with acquire
-- (read) and release (write) field semantics at the CIL level. The
-- strict @atomicModifyMutVar2#@ step is inlined by the lowerer as a
-- direct call of the known update function, so no helper is needed
-- here.
ghcMutVarDef :: CilTypeDef
ghcMutVarDef = mkClass "GhcMutVar" True False
  [ CilField "cell" TObject False True False ]
  [ mkMethod ".ctor" TVoid [("value", TObject)] False
      (baseCtorCall ++ [ILdArg 0, ILdArg 1, IStFld mutVarCell, IRet])
  , mkMethod "New" (TClass mutVarRef) [("value", TObject)] True
      [ ILdArg 0
      , INewObj (CallSite mutVarRef ".ctor" True [] TVoid [TObject])
      , IRet
      ]
  , mkMethod "Read" TObject [("mv", TClass mutVarRef)] True
      [ ILdArg 0, ILdFld mutVarCell, IRet ]
  , mkMethod "Write" TVoid
      [("mv", TClass mutVarRef), ("value", TObject)] True
      [ ILdArg 0, ILdArg 1, IStFld mutVarCell, IRet ]
  ]

-- ----------------------------------------------------------- GhcMVar

mvarRef :: CilTypeRef
mvarRef = rtsRef "GhcMVar"

mvarCell :: FieldRefSite
mvarCell = FieldRefSite mvarRef "cell" TObject

mvarFull :: FieldRefSite
mvarFull = FieldRefSite mvarRef "full" TInt32

mvarEmptyCtor :: CallSite
mvarEmptyCtor = CallSite (rtsRef "MVarEmptyException") ".ctor" True [] TVoid []

-- | Uncontended @MVar#@: a cell plus a full\/empty flag. @Take@ on an
-- empty @MVar#@ throws (blocking is out of scope: only uncontended
-- put\/take sequences verify). @TryTake@ reports @(flag, value)@
-- through the @$unboxed@ pair carrier instead.
ghcMVarDef :: CilTypeDef
ghcMVarDef = mkClass "GhcMVar" True False
  [ CilField "cell" TObject False True False
  , CilField "full" TInt32 False True False
  ]
  [ mkMethod ".ctor" TVoid [("value", TObject), ("full", TInt32)] False
      (baseCtorCall ++
        [ ILdArg 0, ILdArg 1, IStFld mvarCell
        , ILdArg 0, ILdArg 2, IStFld mvarFull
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
  , mkMethod "Put" TVoid
      [("mv", TClass mvarRef), ("value", TObject)] True
      [ ILdArg 0, ILdArg 1, IStFld mvarCell
      , ILdArg 0, ILdcI4 1, IStFld mvarFull
      , IRet
      ]
  , mkStaticLocals "Take" TObject
      [("mv", TClass mvarRef)] [CilLocal TObject False]
      [ ILdArg 0, ILdFld mvarFull, IBrFalse (Label "take$empty")
      , ILdArg 0, ILdFld mvarCell, IStLoc 0
      , ILdArg 0, ILdNull, IStFld mvarCell
      , ILdArg 0, ILdcI4 0, IStFld mvarFull
      , ILdLoc 0, IRet
      , ILabel (Label "take$empty")
      , INewObj mvarEmptyCtor, IThrow
      ]
  , mkStaticLocals "TryTake" (TClass valueTuple2Ref)
      [("mv", TClass mvarRef)] [CilLocal TObject False]
      [ ILdArg 0, ILdFld mvarFull, IBrFalse (Label "try$empty")
      , ILdArg 0, ILdFld mvarCell, IStLoc 0
      , ILdArg 0, ILdNull, IStFld mvarCell
      , ILdArg 0, ILdcI4 0, IStFld mvarFull
      , ILdcI4 1, IBox TInt32, ILdLoc 0
      , INewObj valueTuple2Ctor, IRet
      , ILabel (Label "try$empty")
      , ILdcI4 0, IBox TInt32, ILdNull
      , INewObj valueTuple2Ctor, IRet
      ]
  ]

-- | Thrown by 'GhcMVar.Take' on an empty @MVar#@: blocking is out of
-- scope, so only uncontended put\/take sequences verify (the
-- differential oracle fails loudly on the throw, by design).
mvarEmptyExceptionDef :: CilTypeDef
mvarEmptyExceptionDef = CilTypeDef
  { tdNamespace = rtsAssemblyName
  , tdName = "MVarEmptyException"
  , tdPublic = True
  , tdSealed = True
  , tdAbstract = False
  , tdExtends = sysException
  , tdFields = []
  , tdMethods = [mkMethod ".ctor" TVoid [] False
      [ILdArg 0, ICall exnCtorSite, IRet]]
  }
