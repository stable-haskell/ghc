{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Tier-3 MSTG-to-LLVM lowering policy: FFI, safe points, async
-- exceptions and tail calls.
--
-- 'MstgToLlvmBitcode' lowers first-order strict code plus memoized
-- thunks; the Tier-3 shapes around that core -- general C foreign
-- calls, safe-point/root discipline at calls that may suspend,
-- async-exception masking regions, and guaranteed tail calls with
-- precise-root safepoints -- had no single auditable home. This
-- module is that home: total decision tables plus the small emitters
-- and the fail-closed auditor the lowering calls (or mirrors).
--
-- * FFI (See Note [Tier-3 FFI Parity]): every general C foreign call
--   lowers to a plain @CCC@ call against one @CCC@ declaration per
--   label; prototype drift between note sites refuses loudly.
-- * Safe points (See Note [Safe Points and Roots]): every call that
--   may suspend, relocate or unwind is a safe point; live Haskell
--   roots cross it as explicit arguments (spill-slot ABI) unless the
--   precise-root mode selects a @stackmap@\/@statepoint@ shape, which
--   'resolveRoots' refuses until the writer can declare them
--   (See Note [Vararg Declaration Gap]).
-- * Async exceptions (See Note [Async Masking]): masking regions are
--   balanced @mask@\/@unmask@ primop traces; delivery is observable
--   only at interruptible points outside a masked region.
-- * Tail calls (See Note [Tail-Call Markers]): exact-prototype
--   @fastcc@ tail jumps carry @musttail@, weaker tail jumps carry
--   @tail@, and anything crossing a caller-stack spill lowers plain.
module MstgToLlvm
  ( FfiSafety (..)
  , ForeignCall (..)
  , foreignDecl
  , foreignCall
  , ffiCallClass
  , downcallVariant
  , lowerDowncall
  , mallocForeign
  , freeForeign
  , lowerMalloc
  , lowerFreeForeign
  , byteArrayPayloadOffset
  , lowerByteArrayContents
  , foreignPtrCall
  , CallbackSpec (..)
  , callbackStub
  , adjustorStub
  , FpEvent (..)
  , auditForeignPtrTrace
  , validateCatchArity
  , validateCatchHandlerArity
  , validateRaiseArity
  , checkForeignDrift
  , CallClass (..)
  , isSafePoint
  , isInterruptible
  , asyncDeliverable
  , MaskState (..)
  , maskStep
  , auditMaskBalance
  , MaskPrimop (..)
  , maskPrimopByName
  , maskPrimopArity
  , maskPrimopState
  , validateMaskPrimop
  , maskDepthGlobalName
  , lowerMaskFrameMarker
  , RtsHookPrimop (..)
  , rtsHookPrimopByName
  , rtsHookPrimopArity
  , rtsHookPrimopResultReps
  , validateRtsHookPrimop
  , delayTimespec
  , weakCellBytes
  , weakCellSlot
  , TailSite (..)
  , classifyTail
  , GcRootsMode (..)
  , RootSite (..)
  , RootStrategy (..)
  , selectRoots
  , strategyEncodable
  , resolveRoots
  , StackBound (..)
  , BoundAction (..)
  , stackBoundAction
  , validateStackBound
  , stackDepthGlobalName
  , stackLimitGlobalName
  , defaultStackLimit
  , maxStackLimit
  , lowerStackBoundSeq
  , auditStackBounds
  , auditTier3
  , gepSourceTypeOk
  , phiTypeOk
  , constGepIndexType
  , constGepOk
  , auditGepPhiInst
  , ByteArrayPrimop (..)
  , byteArrayPrimopByName
  , byteArrayPrimopArity
  , isMutableByteArrayPrimop
  , validateByteArrayPrimop
  , validateByteArraySize
  , validateUnboxedSumLayout
  , validateUnboxedSumTag
  , intPrimopFlags
  , validateShiftAmount
  , auditShiftAndIntWidths
  , FloatPrimop (..)
  , floatPrimopByName
  , lowerFloatBinop
  , lowerFloatNegate
  , lowerFloatCmp
  , WidePrimop (..)
  , widePrimopByName
  , lowerWideBinop
  , lowerWideCmp
  , lowerWideNegate
  , lowerWideNot
  , TagPrimop (..)
  , tagPrimopByName
  , tagPrimopArity
  , validateTagPrimop
  , lowerTagPrimop
  , lowerSwitchJumpTable
  , auditSwitchCases
  , lowerMustTailSeq
  , auditFloatWideTail
  , CStringPrimop (..)
  , cstringPrimopByName
  , cstringIsUtf8
  , AddrPrimop (..)
  , addrPrimopByName
  , validateCStringBytes
  , validateUtf8Bytes
  , cstringGlobalType
  , lowerCStringGlobal
  , lowerUtf8Global
  , lowerRodataGlobals
  , sortRodataGlobals
  , lowerCStringPtr
  , PapShape (..)
  , papShape
  , remainingArity
  , lowerPapCall
  , MutVarPrimop (..)
  , mutVarPrimopByName
  , mutVarPrimopArity
  , validateCellType
  , lowerMutVarRead
  , lowerMutVarWrite
  , atomicAlignBytes
  , lowerCasMutVar
  , lowerAtomicModifyMutVarCas
  , lowerAtomicReadIntArray
  , lowerAtomicWriteIntArray
  , MVarPrimop (..)
  , mVarPrimopByName
  , mVarPrimopArity
  , validateMVarPrimop
  , validateMVarPayload
  , MVarHook (..)
  , mVarHook
  , mVarHookLabel
  , mVarIsBlocking
  , lowerMVarHook
  , ArrayPrimop (..)
  , arrayPrimopByName
  , arrayPrimopArity
  , isMutableArrayPrimop
  , validateArrayLength
  , validateArrayElemType
  , lowerArrayLoad
  , lowerArrayStore
  , HandlerFrame (..)
  , handlerFrameType
  , ExnEvent (..)
  , exnPush
  , exnPop
  , exnNearest
  , auditHandlerStack
  , auditCStringPapIORef
  , validatePipeMembers
  , checkPipeStreamBytes
  , FloatConv (..)
  , floatConvByName
  , lowerFloatConv
  , HeapClosureSpec (..)
  , validateHeapClosure
  , closureFunTag
  , closureObjType
  , closureAllocSize
  , lowerHeapClosureAlloc
  , lowerHeapClosureSeq
  , lowerFastccSeq
  , lowerTailccSeq
  , auditTailccFrames
  , auditFloatHeapClosureCc
  , DirectWorkerSpec (..)
  , directWorkerTyOk
  , validateDirectWorker
  , lowerDirectWorkerSeq
  , auditDirectWorkers
  , lowerIndexInt8OffAddr
  , lowerWriteInt8OffAddr
  , lowerWriteWord64Array
  , Simd128Primop (..)
  , simd128PrimopByName
  , isSimd128Type
  , validateSimd128Type
  , lowerSimd128Binop
  , lowerSimd128Negate
  , lowerSimd128Broadcast
  , auditSimd128
  , moduleSymbolNames
  , duplicateModuleSymbols
  , auditSymbolUniqueness
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (producesResult)

import qualified Data.ByteString as BS
import qualified Data.Foldable as Foldable
import Data.List (isPrefixOf, isSuffixOf, sortBy)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set

-- Note [Tier-3 FFI Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- A general C foreign call is a whole-module interface fact, not a
-- call-site spelling: the first note of a label pins its @(return,
-- parameters)@ triple and every later note site must agree, or
-- lowering refuses ('checkForeignDrift', mirroring the drift refusal
-- in 'MstgToLlvmBitcode'). The emitted call itself is always a plain
-- ('TailNone') @CCC@ call ('foreignCall'): a C frame cannot be
-- tail-reused, an unsafe call may suspend the capability, and no
-- in-tree evidence pins any other marker against the LLVM 21
-- verifier, so anything else is refused by 'auditTier3' rather than
-- risked.

-- | Whether a C foreign call may block or run Haskell code.
data FfiSafety = FfiSafe | FfiUnsafe
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | One general C foreign callee: the label plus the pinned ABI.
data ForeignCall = ForeignCall
  { fcLabel  :: !String
  , fcSafety :: !FfiSafety
  , fcRet    :: !LlvmType
  , fcParams :: ![LlvmType]
  } deriving (Eq, Show)

-- | The module-level @CCC@ declaration for a foreign callee.
foreignDecl :: ForeignCall -> LlvmFunc
foreignDecl fc = LlvmFunc
  { funName = fcLabel fc
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = fcRet fc
  , funParams = [(t, []) | t <- fcParams fc]
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }

-- | The call instruction for a foreign callee: always a plain @CCC@
-- call (See Note [Tier-3 FFI Parity]).
foreignCall :: ForeignCall -> [LlvmValue] -> LlvmInst
foreignCall fc args =
  ICall TailNone CCC (TyFun (fcRet fc) (fcParams fc) False)
    (ValGlobal (fcLabel fc)) args []

-- | Fail-closed prototype check for a repeated foreign note: 'Nothing'
-- when the new note agrees with the pinned one, otherwise the refusal.
checkForeignDrift :: ForeignCall -> ForeignCall -> Maybe String
checkForeignDrift old new
  | fcLabel old /= fcLabel new =
      Just ("MstgToLlvm: foreign label mismatch: "
        ++ fcLabel old ++ " /= " ++ fcLabel new)
  | fcSafety old /= fcSafety new =
      Just ("MstgToLlvm: foreign safety drift for " ++ fcLabel old)
  | fcRet old /= fcRet new =
      Just ("MstgToLlvm: foreign return-type drift for " ++ fcLabel old)
  | fcParams old /= fcParams new =
      Just ("MstgToLlvm: foreign parameter drift for " ++ fcLabel old)
  | otherwise = Nothing

-- Note [Tier-3 Downcall and Callback Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'lowerDowncall' is the validated SSA lowering for a general C
-- downcall: it refuses an empty label, a non-value ABI type
-- ('TyLabel'\/@TyMetadata@\/@TyFun@ anywhere in the prototype), and
-- any argument-count disagreement with the pinned prototype, and
-- otherwise emits exactly 'foreignCall' (plain @CCC@, never a tail
-- marker -- a C frame cannot be tail-reused). Safety maps to the
-- call class ('ffiCallClass') so safe points, async delivery and
-- root crossing downstream see @safe-downcall@ and
-- @unsafe-downcall@ (the corpus variant names, 'downcallVariant')
-- through one total table. 'mallocForeign'\/@freeForeign@ pin the
-- libc pair the allocator and finalizers use, with the same
-- validation; a @void@ downcall result (e.g. @free@) must never be
-- consumed as a 'ValTmp' by callers, which 'auditTier3' cannot see
-- and the lowering contract forbids.
--
-- A callback\/adjustor is the mirror image: an external @CCC@
-- definition ('callbackStub') whose body is one plain @CCC@ call to
-- the Haskell target with every stub argument forwarded positionally
-- ('ValArg'), returning the target result (or @ret void@). An
-- adjustor ('adjustorStub') additionally threads the closure
-- environment pointer as argument 0 of the target call, so the
-- C-visible stub signature is @(ptr, params...)@ while the target
-- sees @(ptr, params...)@ too. Both refuse empty or self-recursive
-- names and non-value ABI types instead of emitting stubs the
-- LLVM 21 verifier would reject or that would loop forever.
--
-- 'auditForeignPtrTrace' pins the finalization discipline of the
-- LLVM lane (See Note [ForeignPtr Finalizers] in
-- @MstgToLlvmBitcode@): allocation opens the trace, touching after
-- finalization refuses, a second finalization refuses, and a
-- finalization with no allocation refuses -- finalizers run
-- exactly once. 'validateCatchArity' pins the @catch#@ probe shape
-- (three arguments: state, action, handler; the handler itself is
-- discarded by the LLVM lane, See Note [Exceptions Are
-- Uncatchable] there) so arity drift refuses here, at the parity
-- layer, rather than deep in the big lowering.

-- | Total check: is this a value type an FFI prototype may spell?
validAbiType :: LlvmType -> Bool
validAbiType t = case t of
  TyLabel -> False
  TyMetadata -> False
  TyFun {} -> False
  TyArray _ e -> validAbiType e
  TyVector _ e -> validAbiType e
  TyStruct _ es -> all validAbiType es
  _ -> True

-- | Map FFI safety to the safe-point call class.
ffiCallClass :: FfiSafety -> CallClass
ffiCallClass FfiSafe = CcForeignSafe
ffiCallClass FfiUnsafe = CcForeignUnsafe

-- | Corpus variant name for a downcall safety class.
downcallVariant :: FfiSafety -> String
downcallVariant FfiSafe = "safe-downcall"
downcallVariant FfiUnsafe = "unsafe-downcall"

-- | Validate and lower one general C downcall to its plain @CCC@
-- SSA call. Fail-closed on empty label, non-value ABI types and
-- arity disagreement with the pinned prototype.
lowerDowncall :: ForeignCall -> [LlvmValue] -> Either String LlvmInst
lowerDowncall fc args
  | null (fcLabel fc) =
      Left "MstgToLlvm: foreign downcall with an empty label"
  | not (all validAbiType (fcRet fc : fcParams fc)) =
      Left ("MstgToLlvm: foreign downcall " ++ fcLabel fc
        ++ " uses a non-value ABI type in its prototype")
  | length args /= length (fcParams fc) =
      Left ("MstgToLlvm: foreign downcall " ++ fcLabel fc
        ++ " arity disagrees: prototype needs "
        ++ show (length (fcParams fc)) ++ " args, got "
        ++ show (length args))
  | otherwise = Right (foreignCall fc args)

-- | Pinned @malloc@ prototype (@ptr @malloc(i64)@, unsafe).
mallocForeign :: ForeignCall
mallocForeign = ForeignCall "malloc" FfiUnsafe TyPtr [TyInt 64]

-- | Pinned @free@ prototype (@void @free(ptr)@, unsafe).
freeForeign :: ForeignCall
freeForeign = ForeignCall "free" FfiUnsafe TyVoid [TyPtr]

-- | Validate and lower a @malloc(size)@ downcall.
lowerMalloc :: LlvmValue -> Either String LlvmInst
lowerMalloc size = lowerDowncall mallocForeign [size]

-- | Validate and lower a @free(ptr)@ downcall (void result).
lowerFreeForeign :: LlvmValue -> Either String LlvmInst
lowerFreeForeign ptr = lowerDowncall freeForeign [ptr]

-- Note [ByteArray and Addr Foreign Pointer Lanes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @ByteArray#@\/@MutableByteArray#@ buffer carries its exact byte
-- count in word 0 (See Note [Byte-Array Sizes and Typed Element
-- Lanes] in @MstgToLlvmBitcode@), so a C callee must never receive
-- the buffer pointer itself: it receives the payload address, formed
-- by 'lowerByteArrayContents' as an inbounds @i8@ GEP past the
-- 8-byte header ('byteArrayPayloadOffset'), exactly the
-- @mutableByteArrayContents#@\/@byteArrayContents#@ primop lane. An
-- @Addr#@ argument already is that payload address and crosses a
-- foreign call unchanged on the pointer lane ('foreignPtrCall'
-- requires at least one @TyPtr@ parameter, so a pointer-lane call
-- can never be mis-emitted as a scalar-only downcall). Both lanes
-- refuse fail-closed on a non-pointer lane, an empty label, a
-- non-value ABI type, or arity drift (via 'lowerDowncall').

-- | Byte offset of a byte-array payload past its exact-count header.
byteArrayPayloadOffset :: Integer
byteArrayPayloadOffset = 8

-- | Lower @byteArrayContents#@\/@mutableByteArrayContents#@: the
-- payload address of a byte-array buffer. Fail-closed on any
-- non-pointer lane (a scalar can never be a buffer base).
lowerByteArrayContents :: LlvmValue -> LlvmType -> Either String LlvmInst
lowerByteArrayContents v TyPtr =
  Right (IGetElementPtr True (TyInt 8) v
    [ValConst (ConstInt (TyInt 64) byteArrayPayloadOffset)])
lowerByteArrayContents _ t =
  Left ("MstgToLlvm: byte-array contents needs a pointer lane, got: "
    ++ show t)

-- | Lower a C downcall carrying at least one @Addr#@\/pointer-lane
-- argument (the byte-array payload lane above). Fail-closed when
-- the pinned prototype has no pointer parameter at all.
foreignPtrCall :: ForeignCall -> [LlvmValue] -> Either String LlvmInst
foreignPtrCall fc args
  | TyPtr `notElem` fcParams fc =
      Left ("MstgToLlvm: foreign call " ++ fcLabel fc
        ++ " has no Addr#/pointer argument")
  | otherwise = lowerDowncall fc args

-- | One C-visible callback\/adjustor stub: stub name, Haskell target
-- label, return type and the C-visible parameter types (for an
-- adjustor, excluding the leading environment pointer the stub
-- itself adds).
data CallbackSpec = CallbackSpec
  { cbStubName :: !String
  , cbTarget   :: !String
  , cbRet      :: !LlvmType
  , cbParams   :: ![LlvmType]
  } deriving (Eq, Show)

stubRefusal :: CallbackSpec -> String -> Either String ()
stubRefusal spec what
  | null (cbStubName spec) =
      Left ("MstgToLlvm: " ++ what ++ " stub with an empty name")
  | null (cbTarget spec) =
      Left ("MstgToLlvm: " ++ what ++ " stub " ++ cbStubName spec
        ++ " with an empty target label")
  | cbStubName spec == cbTarget spec =
      Left ("MstgToLlvm: " ++ what ++ " stub " ++ cbStubName spec
        ++ " is self-recursive")
  | not (all validAbiType (cbRet spec : cbParams spec)) =
      Left ("MstgToLlvm: " ++ what ++ " stub " ++ cbStubName spec
        ++ " uses a non-value ABI type in its prototype")
  | otherwise = Right ()

mkStub :: CallbackSpec -> [LlvmType] -> [LlvmType] -> [LlvmValue] -> LlvmFunc
mkStub spec stubParams targetParams callArgs = LlvmFunc
  { funName = cbStubName spec
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = cbRet spec
  , funParams = [(t, []) | t <- stubParams]
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry" insts]
  }
  where
    call = ICall TailNone CCC
      (TyFun (cbRet spec) targetParams False)
      (ValGlobal (cbTarget spec)) callArgs []
    insts = case cbRet spec of
      TyVoid -> [call, IRet Nothing]
      ret -> [call, IRet (Just (ret, ValTmp 0))]

-- | Lower a callback stub: external @CCC@ definition forwarding
-- every argument to the Haskell target and returning its result.
callbackStub :: CallbackSpec -> Either String LlvmFunc
callbackStub spec = case stubRefusal spec "callback" of
  Left err -> Left err
  Right () -> Right (mkStub spec (cbParams spec) (cbParams spec)
    [ValArg i | i <- [0 .. length (cbParams spec) - 1]])

-- | Lower an adjustor stub: external @CCC@ definition whose first
-- C argument is the closure environment pointer, forwarded to the
-- Haskell target as its first argument ahead of the C arguments.
adjustorStub :: CallbackSpec -> Either String LlvmFunc
adjustorStub spec = case stubRefusal spec "adjustor" of
  Left err -> Left err
  Right () -> Right (mkStub spec (TyPtr : cbParams spec)
    (TyPtr : cbParams spec)
    [ValArg i | i <- [0 .. length (cbParams spec)]])

-- | One event in a @ForeignPtr@ lifetime trace (LLVM lane).
data FpEvent = FpAlloc | FpTouch | FpFinalize
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Audit a @ForeignPtr@ trace: finalizers run exactly once, no
-- touch after finalization, no finalization without allocation.
-- 'Nothing' when the trace respects the discipline.
auditForeignPtrTrace :: [FpEvent] -> Maybe String
auditForeignPtrTrace events = case Foldable.foldl' step (False, False, Nothing) events of
  (_, _, Just err) -> Just err
  (_, _, Nothing) -> Nothing
  where
    step :: (Bool, Bool, Maybe String) -> FpEvent -> (Bool, Bool, Maybe String)
    step (live, done, Just err) _ = (live, done, Just err)
    step (_, _, Nothing) FpAlloc = (True, False, Nothing)
    step (_, True, Nothing) FpTouch =
      (False, True, Just "MstgToLlvm: ForeignPtr touched after finalization")
    step (_, True, Nothing) FpFinalize =
      (False, True, Just "MstgToLlvm: ForeignPtr finalized twice")
    step (True, _, Nothing) FpTouch = (True, False, Nothing)
    step (False, _, Nothing) FpTouch =
      (False, False, Just "MstgToLlvm: ForeignPtr touched without allocation")
    step (True, _, Nothing) FpFinalize = (False, True, Nothing)
    step (False, _, Nothing) FpFinalize =
      (False, False, Just "MstgToLlvm: ForeignPtr finalized without allocation")

-- | Pin the @catch#@ probe arity (state, action, handler = 3):
-- any other arity fails closed at the parity layer.
validateCatchArity :: Int -> Either String ()
validateCatchArity n
  | n == 3 = Right ()
  | otherwise = Left ("MstgToLlvm: catch# needs 3 args, got " ++ show n)

-- | Pin the @catch#@ handler arity beyond its captures
-- (exception, state = 2): the status-return lowering in
-- 'MstgToLlvmBitcode' calls the handler with exactly those two
-- trailing slots, so any other count fails closed at this layer.
validateCatchHandlerArity :: Int -> Either String ()
validateCatchHandlerArity n
  | n == 2 = Right ()
  | otherwise = Left
      ("MstgToLlvm: catch# handler needs 2 args beyond captures, got "
        ++ show n)

-- | Pin the @raise#@\/@raiseIO#@\/@throw#@ arity floor: the first
-- argument is the exception payload (trailing state tokens are
-- evaluated and discarded by the lowering), so zero arguments
-- fail closed at this layer.
validateRaiseArity :: Int -> Either String ()
validateRaiseArity n
  | n >= 1 = Right ()
  | otherwise = Left
      ("MstgToLlvm: raise# needs at least 1 arg (exception), got "
        ++ show n)

-- Note [Safe Points and Roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A safe point is any call that may suspend the fiber, relocate roots
-- or unwind Haskell frames: allocation, thunk forcing, yields and
-- foreign calls (only a noreturn trap is provably not one, so the
-- predicate is conservative and fail-closed). Live Haskell roots may
-- never exist solely in native registers or LLVM stack slots across
-- such a call ('INV-STACK-003'): the encodable strategy threads them
-- as explicit call arguments -- the spill-slot ABI -- while the
-- precise-root mode ('RootsPrecise') names @stackmap@ (frameless tail
-- jumps) or @statepoint@ shapes that 'resolveRoots' refuses until the
-- writer can emit them (See Note [Vararg Declaration Gap]).

-- | What a call may do to the fiber, for safe-point classification.
data CallClass
  = CcDirect
    -- ^ Direct Haskell call (may still allocate, hence a safe point).
  | CcAlloc
    -- ^ Heap allocation or allocator slow path.
  | CcForce
    -- ^ Thunk forcing (@mstg.forceThunk@: blackholes, may unwind).
  | CcYield
    -- ^ Scheduler yield: suspends unconditionally.
  | CcForeignSafe
    -- ^ Safe foreign call: may block with the capability released.
  | CcForeignUnsafe
    -- ^ Unsafe foreign call: runs on the capability, may suspend.
  | CcRuntimeTrap
    -- ^ Noreturn runtime trap (@llvm.trap@ family): never returns.
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Whether calls of this class are safe points
-- (See Note [Safe Points and Roots]).
isSafePoint :: CallClass -> Bool
isSafePoint CcRuntimeTrap = False
isSafePoint _ = True

-- | Whether async exceptions may be delivered at calls of this class:
-- only scheduler and foreign-boundary points observe delivery.
isInterruptible :: CallClass -> Bool
isInterruptible CcYield = True
isInterruptible CcForeignSafe = True
isInterruptible CcForeignUnsafe = True
isInterruptible _ = False

-- Note [Async Masking]
-- ~~~~~~~~~~~~~~~~~~~
-- Masking state is a balanced region discipline over the
-- @maskAsyncExceptions#@\/@unmaskAsyncExceptions#@ primop trace:
-- regions nest ('auditMaskBalance' counts depth), unmasking without an
-- open region refuses, and leaving a region open refuses. Delivery is
-- observable only at interruptible points outside a masked region
-- ('asyncDeliverable'); masking transitions themselves are total
-- ('maskStep' leaves every other primop unchanged), so an unknown
-- primop can never silently flip the state.

-- | Async-exception masking state of the fiber.
data MaskState = Masked | Unmasked
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | One masking primop shape (both take @$action@ and the trailing
-- @State#@ token, exactly the two-argument shape the bitcode
-- lowering runs inline).
data MaskPrimop = MaskAsync | UnmaskAsync
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Classify a masking primop spelling; 'Nothing' for any other
-- primop (never a silent default).
maskPrimopByName :: String -> Maybe MaskPrimop
maskPrimopByName "maskAsyncExceptions#" = Just MaskAsync
maskPrimopByName "unmaskAsyncExceptions#" = Just UnmaskAsync
maskPrimopByName _ = Nothing

-- | Every masking primop takes exactly two operands: the action
-- closure and the @State#@ token.
maskPrimopArity :: MaskPrimop -> Int
maskPrimopArity _ = 2

-- | The masking state a primop establishes on entry.
maskPrimopState :: MaskPrimop -> MaskState
maskPrimopState MaskAsync = Masked
maskPrimopState UnmaskAsync = Unmasked

-- | Fail-closed arity check for a masking primop spelling: unknown
-- names and any arity but two refuse.
validateMaskPrimop :: String -> Int -> Either String ()
validateMaskPrimop name nargs = case maskPrimopByName name of
  Nothing -> Left ("MstgToLlvm: unknown mask primop: " ++ name)
  Just primop
    | nargs == maskPrimopArity primop -> Right ()
    | otherwise -> Left ("MstgToLlvm: " ++ name ++ " needs "
        ++ show (maskPrimopArity primop) ++ " arg, got " ++ show nargs)

-- | Fold one primop name into the masking state (total: unknown
-- primops leave the state unchanged, See Note [Async Masking]).
maskStep :: MaskState -> String -> MaskState
maskStep s name = maybe s maskPrimopState (maskPrimopByName name)

-- | Check a primop trace for balanced masking regions: 'Nothing' when
-- every @unmask@ closes an open @mask@ region and no region is left
-- open, otherwise the fail-closed refusal.
auditMaskBalance :: [String] -> Maybe String
auditMaskBalance prims = case Foldable.foldl' step (0 :: Int, Nothing) prims of
  (_, Just err) -> Just err
  (depth, Nothing)
    | depth == 0 -> Nothing
    | otherwise ->
        Just "MstgToLlvm: mask region left open at end of trace"
  where
    step :: (Int, Maybe String) -> String -> (Int, Maybe String)
    step (!depth, Just err) _ = (depth, Just err)
    step (!depth, Nothing) p
      | maskPrimopByName p == Just MaskAsync = (depth + 1, Nothing)
      | maskPrimopByName p == Just UnmaskAsync =
          if depth == 0
            then (depth, Just
              "MstgToLlvm: unmaskAsyncExceptions# without an open mask region")
            else (depth - 1, Nothing)
      | otherwise = (depth, Nothing)

-- | Whether async delivery is observable at a call of this class in
-- this masking state (See Note [Async Masking]).
asyncDeliverable :: MaskState -> CallClass -> Bool
asyncDeliverable Unmasked cc = isInterruptible cc
asyncDeliverable Masked _ = False

-- Note [W276 Explicit Mask Frames]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The bitcode lowering runs the masked action inline (no async
-- delivery source exists on that lane yet, See Note [Async
-- Masking]), so the masking state is otherwise unobservable in the
-- emitted IR. This section makes the frame transition explicit:
-- entering a @maskAsyncExceptions#@ region stores @1@, and leaving
-- it via @unmaskAsyncExceptions#@ stores @0@, into the explicit-stack
-- cell named by 'maskDepthGlobalName' (an @i64@ word on the
-- explicit Haskell stack, never a Java/native local: INV-STACK-003).
-- 'lowerMaskFrameMarker' is the single fail-closed emitter for that
-- store; unknown spellings refuse instead of silently leaving the
-- frame state stale, and 'auditMaskBalance' above remains the pure
-- balance discipline over the same spellings.

-- | Name of the explicit mask-depth cell (one @i64@ word).
maskDepthGlobalName :: String
maskDepthGlobalName = "mstg.maskDepth"

-- | Lower one masking primop as an explicit frame marker: a plain
-- @i64@ store of @1@ (@mask@) or @0@ (@unmask@) through the depth
-- cell pointer. Unknown spellings refuse.
lowerMaskFrameMarker :: String -> LlvmValue -> Either String LlvmInst
lowerMaskFrameMarker name cell = case maskPrimopByName name of
  Just primop ->
    let depth = case maskPrimopState primop of
          Masked -> 1
          Unmasked -> 0
    in Right (IStore
      (ValConst (ConstInt (TyInt 64) depth)) cell (Just 8) False)
  Nothing -> Left ("MstgToLlvm: unknown mask primop: " ++ name)

-- Note [W279 RTS Concurrency and Weak/Stable Hooks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The five RTS capability primops of this slice share one auditable
-- shape table so the bitcode lowering ('MstgToLlvmBitcode') refuses
-- arity or result-rep drift before emitting anything: 'fork#' spawns
-- an operating-system thread, 'yield#' yields the timeslice,
-- 'delay#' sleeps for a microsecond count, 'mkWeak#' builds a weak
-- cell, and 'makeStablePtr#' pins a payload as a stable pointer.
-- Arity counts the erased @State#@ token; result reps exclude it
-- (the convention every neighbouring lane in the bitcode dispatch
-- already observes). 'deRefWeak#' rides along as the read half of
-- the 'mkWeak#' cell: this lane has no collector, so a weak cell is
-- live for its whole (externally rooted) lifetime and dereference
-- observes the stored value with the live flag. 'delayTimespec' is
-- the pure split the @nanosleep@ emission mirrors instruction for
-- instruction (negative counts clamp to zero, never a negative
-- @timespec@), and the weak cell is pinned at three pointer slots:
-- key at byte 0, value at byte 8, finalizer at byte 16.
-- See Note [W279 RTS Concurrency and Weak/Stable Hooks] at
-- 'delayPrim', 'mkWeakPrim' and 'yieldPrim' in 'MstgToLlvmBitcode'.

-- | One RTS concurrency\/weak\/stable hook primop.
data RtsHookPrimop
  = RtsFork
  | RtsYield
  | RtsDelay
  | RtsMkWeak
  | RtsDeRefWeak
  | RtsMakeStablePtr
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Classify an RTS hook spelling; 'Nothing' for any other primop.
rtsHookPrimopByName :: String -> Maybe RtsHookPrimop
rtsHookPrimopByName "fork#" = Just RtsFork
rtsHookPrimopByName "yield#" = Just RtsYield
rtsHookPrimopByName "delay#" = Just RtsDelay
rtsHookPrimopByName "mkWeak#" = Just RtsMkWeak
rtsHookPrimopByName "deRefWeak#" = Just RtsDeRefWeak
rtsHookPrimopByName "makeStablePtr#" = Just RtsMakeStablePtr
rtsHookPrimopByName _ = Nothing

-- | Operand count including the trailing @State#@ token.
rtsHookPrimopArity :: RtsHookPrimop -> Int
rtsHookPrimopArity RtsFork = 2
rtsHookPrimopArity RtsYield = 1
rtsHookPrimopArity RtsDelay = 2
rtsHookPrimopArity RtsMkWeak = 4
rtsHookPrimopArity RtsDeRefWeak = 2
rtsHookPrimopArity RtsMakeStablePtr = 2

-- | Result rep count excluding the @State#@ result.
rtsHookPrimopResultReps :: RtsHookPrimop -> Int
rtsHookPrimopResultReps RtsFork = 1
rtsHookPrimopResultReps RtsYield = 0
rtsHookPrimopResultReps RtsDelay = 0
rtsHookPrimopResultReps RtsMkWeak = 1
rtsHookPrimopResultReps RtsDeRefWeak = 2
rtsHookPrimopResultReps RtsMakeStablePtr = 1

-- | Fail-closed shape check: unknown names, arity drift and
-- result-rep drift all refuse with the pinned counts.
validateRtsHookPrimop :: String -> Int -> Int -> Either String ()
validateRtsHookPrimop name nargs nrets = case rtsHookPrimopByName name of
  Nothing -> Left ("MstgToLlvm: unknown RTS hook primop: " ++ name)
  Just primop
    | nargs /= rtsHookPrimopArity primop ->
        Left ("MstgToLlvm: " ++ name ++ " needs "
          ++ show (rtsHookPrimopArity primop) ++ " args, got " ++ show nargs)
    | nrets /= rtsHookPrimopResultReps primop ->
        Left ("MstgToLlvm: " ++ name ++ " needs "
          ++ show (rtsHookPrimopResultReps primop)
          ++ " result reps, got " ++ show nrets)
    | otherwise -> Right ()

-- | Split a @threadDelay#@ microsecond count into the @(seconds,
-- nanoseconds)@ fields of a POSIX @timespec@: negative counts clamp
-- to zero (the @nanosleep@ lane) and the nanosecond field stays in
-- @[0, 999999000]@ by construction.
delayTimespec :: Integer -> (Integer, Integer)
delayTimespec micros
  | micros <= 0 = (0, 0)
  | otherwise = (micros `div` 1000000, (micros `rem` 1000000) * 1000)

-- | Weak cell size in bytes: three pointer slots (see the Note).
weakCellBytes :: Int
weakCellBytes = 24

-- | Byte offset of a weak cell slot: 0 key, 1 value, 2 finalizer;
-- any other slot refuses instead of reading/writing past the cell.
weakCellSlot :: Int -> Maybe Int
weakCellSlot 0 = Just 0
weakCellSlot 1 = Just 8
weakCellSlot 2 = Just 16
weakCellSlot _ = Nothing

-- Note [Tail-Call Markers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- The marker is a pure function of the tail site ('classifyTail'):
-- non-tail positions and anything crossing a caller-stack spill lower
-- plain (a @tail@\/@musttail@ jump would hand the callee a frame under
-- which the packed overflow struct dangles, mirroring @tailKindFor@);
-- vararg callees lower plain (no in-tree evidence pins a vararg tail
-- marker against the LLVM 21 verifier); convention or prototype
-- disagreement keeps the @tail@ hint; exact-prototype same-convention
-- tail jumps upgrade to @musttail@. The dataflow half -- the
-- @musttail@ call immediately preceding a @ret@ that carries it --
-- stays with the writer's validity pass; 'auditTier3' checks every
-- claim 'classifyTail' makes against the emitted instruction.

-- | The facts about one call site that decide its tail marker.
data TailSite = TailSite
  { tsTailPos    :: !Bool
    -- ^ The call value is returned directly by the caller.
  , tsSpillsStack :: !Bool
    -- ^ Caller-stack addresses (overflow struct) cross the call.
  , tsCallerCc   :: !CallConv
    -- ^ Calling convention of the enclosing function.
  , tsCalleeCc   :: !CallConv
    -- ^ Calling convention of the call instruction.
  , tsProtoMatch :: !Bool
    -- ^ Full @(return, parameters)@ agreement with the callee.
  , tsVararg     :: !Bool
    -- ^ The call-site function type is variadic.
  , tsCallerRet  :: !LlvmType
    -- ^ Return type of the enclosing function.
  } deriving (Eq, Show)

-- | Decide the tail marker for a site (See Note [Tail-Call Markers]).
classifyTail :: TailSite -> TailKind
classifyTail site
  | not (tsTailPos site) = TailNone
  | tsSpillsStack site = TailNone
  | tsVararg site = TailNone
  | tsCallerCc site /= tsCalleeCc site = TailCall
  | not (tsProtoMatch site) = TailCall
  | otherwise = TailMustTail

-- Note [Vararg Declaration Gap]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- LLVM 21 verifies intrinsics against their true signatures: a
-- @llvm.experimental.stackmap@ call site must be variadic
-- (@llvm-dis@ prints @call void (i64, i32, ...)@), and a
-- non-variadic declaration is rejected (@Callsite was not defined
-- with variable arguments!@), as is a fixed-arity re-declaration
-- (@Intrinsic has incorrect argument type!@ -- both confirmed against
-- LLVM 21.1.8 @opt -passes=verify@). The pure-Haskell writer encodes
-- every declaration from 'LlvmFunc', which carries no variadic
-- marker, so the stackmap\/statepoint declarations come out
-- non-variadic -- and the token-returning @gc.statepoint@ shape is
-- doubly unencodable ('LlvmType' has no token type). Until the writer
-- learns variadic declarations, precise-root safepoints are refused
-- ('resolveRoots' fails closed) and roots cross safe points through
-- the spill-slot ABI, which verifies today.

-- | Which root discipline a precise collector would want.
data GcRootsMode = RootsConservative | RootsPrecise
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | The facts about one safe point that decide its root strategy.
data RootSite = RootSite
  { rsLiveRoots :: !Bool
    -- ^ Live Haskell roots cross the call.
  , rsPrecise   :: !GcRootsMode
    -- ^ Whether the precise-root shapes may be selected.
  , rsFrameless :: !Bool
    -- ^ No caller-stack addresses cross (tail-jump frame reuse).
  } deriving (Eq, Show)

-- | How live roots cross a safe point.
data RootStrategy
  = RootsNone
    -- ^ No roots cross (or no safe point): nothing to do.
  | RootsSpillSlot
    -- ^ Roots cross as explicit call arguments (spill-slot ABI).
  | RootsStackmap
    -- ^ Frameless safepoint records roots via @llvm.experimental.stackmap@.
  | RootsStatepoint
    -- ^ Safepoint relocates roots via @llvm.experimental.gc.statepoint@.
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Select the root strategy for a site and call class
-- (See Note [Safe Points and Roots]).
selectRoots :: RootSite -> CallClass -> RootStrategy
selectRoots site cc
  | not (isSafePoint cc) = RootsNone
  | not (rsLiveRoots site) = RootsNone
  | rsPrecise site == RootsConservative = RootsSpillSlot
  | rsFrameless site = RootsStackmap
  | otherwise = RootsStatepoint

-- | Whether the strategy can be emitted by the writer today
-- (See Note [Vararg Declaration Gap]).
strategyEncodable :: RootStrategy -> Bool
strategyEncodable RootsNone = True
strategyEncodable RootsSpillSlot = True
strategyEncodable _ = False

-- | Resolve a site to an emittable strategy, failing closed when the
-- selected shape cannot be declared correctly today.
resolveRoots :: RootSite -> CallClass -> Either String RootStrategy
resolveRoots site cc = case selectRoots site cc of
  RootsStackmap ->
    Left ("MstgToLlvm: stackmap safepoint needs a variadic declaration "
      ++ "the writer cannot emit (see Note [Vararg Declaration Gap]); "
      ++ "spill roots instead")
  RootsStatepoint ->
    Left ("MstgToLlvm: statepoint safepoint needs a token-returning "
      ++ "variadic declaration the writer cannot emit "
      ++ "(see Note [Vararg Declaration Gap]); spill roots instead")
  s -> Right s

-- Note [W280 Explicit Safe-Point Stack Bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The explicit Haskell stack bound is a pair of module words, never
-- a native register or Java local ('INV-STACK-001', 'INV-STACK-002'):
-- @mstg.stackDepth@ counts outstanding recursive-closure tail
-- bounces and @mstg.stackLimit@ pins the bound they are checked
-- against. Every safe point ('isSafePoint': allocation, thunk
-- forcing, direct and foreign calls -- never a noreturn trap) emits
-- an explicit check, load-depth / load-limit / @icmp sge@ /
-- conditional branch to an overflow trap block (the bitcode
-- lowering traps there via @mstg.abort@ + @unreachable@) or the
-- continuation block. Recursive-closure tail sites -- the
-- non-@musttail@ fallback in @lowerDirectTail@, where neither a
-- phi backedge nor a frame-reusing jump bounds the native stack --
-- additionally increment the depth word before checking
-- ('BoundBounce', one bounded bounce per tail jump), so deep
-- closure recursion trips the pinned limit instead of overflowing
-- the native stack. Frame-reusing @musttail@ shapes and SSA phi
-- loops need no bounce: they hold O(1) native stack by
-- construction (See Note [Tail-Call Fastcc Continuation Jumps] in
-- 'MstgToLlvmBitcode' and Note [W273 Tailcc Mutual Recursion and
-- Frame Invariants] above). 'auditStackBounds' pins the emitted
-- shapes fail-closed: the depth global is an @i64@ zero word, the
-- limit global is an @i64@ pinned to 'defaultStackLimit', no
-- function body stores to the limit, and every depth store is
-- paired with a signed @>=@ check in the same function.

-- | Name of the explicit stack depth counter (one @i64@ word).
stackDepthGlobalName :: String
stackDepthGlobalName = "mstg.stackDepth"

-- | Name of the pinned stack limit word.
stackLimitGlobalName :: String
stackLimitGlobalName = "mstg.stackLimit"

-- | Default explicit-stack bound: outstanding recursive-closure
-- bounces trap past one million instead of growing the native
-- stack without bound.
defaultStackLimit :: Integer
defaultStackLimit = 1000000

-- | Largest admissible pinned stack limit; anything above refuses
-- so the bound stays a real bound, never an unbounded word.
maxStackLimit :: Integer
maxStackLimit = 1000000000

-- | The facts about one safe point that decide its stack bound.
data StackBound = StackBound
  { sbClass     :: !CallClass
    -- ^ Safe-point call class of the site.
  , sbRecursive :: !Bool
    -- ^ The site is a recursive-closure tail bounce.
  , sbLimit     :: !Integer
    -- ^ Pinned limit the emission checks against.
  } deriving (Eq, Show)

-- | How a safe point observes the explicit stack bound.
data BoundAction
  = BoundNone
    -- ^ Not a safe point (noreturn trap): emit nothing.
  | BoundCheck
    -- ^ Load depth and limit; branch to overflow at or past it.
  | BoundBounce
    -- ^ Increment depth, then check: one bounded bounce.
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Decide the bound action for a site (See Note [W280 Explicit
-- Safe-Point Stack Bounds]): only safe points check, and only
-- recursive-closure tail sites bounce.
stackBoundAction :: StackBound -> BoundAction
stackBoundAction sb
  | not (isSafePoint (sbClass sb)) = BoundNone
  | sbRecursive sb = BoundBounce
  | otherwise = BoundCheck

-- | Fail-closed limit validation: the pinned bound must be
-- positive and at most 'maxStackLimit'.
validateStackBound :: StackBound -> Either String ()
validateStackBound sb
  | sbLimit sb <= 0 =
      Left ("MstgToLlvm: non-positive stack limit: " ++ show (sbLimit sb))
  | sbLimit sb > maxStackLimit =
      Left ("MstgToLlvm: excessive stack limit: " ++ show (sbLimit sb))
  | otherwise = Right ()

-- | Lower the stack-bound sequence for one safe point: the depth
-- (incremented first for a bounce), the limit, a signed @>=@
-- compare, and a conditional branch from the overflow block to
-- the continuation block. @firstTmp@ is the first free temporary
-- index, exactly the producer discipline of 'lowerMustTailSeq'.
-- Fails closed on an invalid limit; a non-safe-point site emits
-- nothing.
lowerStackBoundSeq
  :: StackBound -> String -> String -> Int -> Either String [LlvmInst]
lowerStackBoundSeq sb contBlk ovfBlk firstTmp =
  case validateStackBound sb of
    Left e -> Left e
    Right () -> Right $ case stackBoundAction sb of
      BoundNone -> []
      BoundCheck ->
        [ ILoad (TyInt 64) (ValGlobal stackDepthGlobalName) (Just 8) False
        , ILoad (TyInt 64) (ValGlobal stackLimitGlobalName) (Just 8) False
        , ICmp ICmpSge (TyInt 64) (ValTmp firstTmp) (ValTmp (firstTmp + 1))
        , ICondBr (ValTmp (firstTmp + 2)) ovfBlk contBlk
        ]
      BoundBounce ->
        [ ILoad (TyInt 64) (ValGlobal stackDepthGlobalName) (Just 8) False
        , IBinop BAdd [] (TyInt 64) (ValTmp firstTmp)
            (ValConst (ConstInt (TyInt 64) 1))
        , IStore (ValTmp (firstTmp + 1)) (ValGlobal stackDepthGlobalName)
            (Just 8) False
        , ILoad (TyInt 64) (ValGlobal stackLimitGlobalName) (Just 8) False
        , ICmp ICmpSge (TyInt 64) (ValTmp (firstTmp + 1))
            (ValTmp (firstTmp + 2))
        , ICondBr (ValTmp (firstTmp + 3)) ovfBlk contBlk
        ]

-- | Fail-closed whole-module stack-bound audit (See Note [W280
-- Explicit Safe-Point Stack Bounds]): 'Nothing' when the bound
-- globals carry their pinned shapes, no function stores to the
-- limit, and every depth store is paired with a signed @>=@ check
-- in the same function.
auditStackBounds :: LlvmModule -> Maybe String
auditStackBounds m =
  firstJustMay (map auditGlob (modGlobals m)
    ++ map auditFunc (modFuncs m))
  where
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditGlob g
      | globName g == stackDepthGlobalName =
          if globType g == TyInt 64
            && globInit g == Just (ConstInt (TyInt 64) 0)
            then Nothing
            else Just ("MstgToLlvm: stack depth global must be an "
              ++ "i64 zero word: " ++ globName g)
      | globName g == stackLimitGlobalName =
          if globType g == TyInt 64
            && globInit g == Just (ConstInt (TyInt 64) defaultStackLimit)
            then Nothing
            else Just ("MstgToLlvm: stack limit global must be an i64 "
              ++ "word pinned to the default limit: " ++ globName g)
      | otherwise = Nothing
    auditFunc f = case funBody f of
      Nothing -> Nothing
      Just blocks ->
        let insts = concatMap blockInsts blocks
        in if any (isStoreTo stackLimitGlobalName) insts
             then Just ("MstgToLlvm: store to the pinned stack limit "
               ++ "refused in " ++ funName f)
             else if any (isStoreTo stackDepthGlobalName) insts
               && not (any isSgeCheck insts)
               then Just ("MstgToLlvm: stack depth bounce without a "
                 ++ "paired sge check refused in " ++ funName f)
               else Nothing
    isStoreTo name (IStore _ (ValGlobal n) _ _) = n == name
    isStoreTo _ _ = False
    isSgeCheck (ICmp ICmpSge (TyInt 64) _ _) = True
    isSgeCheck _ = False

-- Note [W296 Symbol Uniqueness]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Functions, globals and aliases share one module-level symbol
-- table in LLVM: two definitions (or a definition and a declaration)
-- under one name are a verifier error the writer would otherwise
-- encode faithfully, and name-keyed lookups elsewhere in the
-- pipeline silently keep only one of them. Pre-W296 the linter
-- built its function map and symbol set through collapsing
-- containers, so a module spelling one name twice linted clean.
-- 'duplicateModuleSymbols' is the one total classifier shared by
-- the linter ('BitcodeLinter', as 'LintMalformed' issues) and the
-- lowering seal ('MstgToLlvmBitcode', via 'auditSymbolUniqueness'):
-- each repeated name is reported once, in first-repeat order, and
-- empty names are reported like any other (the linter additionally
-- refuses them as malformed names).

-- | Every module-level symbol name, in emission order: globals,
-- then aliases, then functions (the writer's table order).
moduleSymbolNames :: LlvmModule -> [String]
moduleSymbolNames m =
  map globName (modGlobals m)
    ++ map aliasName (modAliases m)
    ++ map funName (modFuncs m)

-- | Names bound more than once in one module, each reported once
-- in the order its first repeat occurs. Total: the empty module
-- and the duplicate-free module both return @[]@.
duplicateModuleSymbols :: LlvmModule -> [String]
duplicateModuleSymbols m = go Set.empty Set.empty (moduleSymbolNames m)
  where
    go :: Set String -> Set String -> [String] -> [String]
    go _ _ [] = []
    go seen reported (n : rest)
      | Set.member n reported = go seen reported rest
      | Set.member n seen =
          n : go (Set.insert n seen) (Set.insert n reported) rest
      | otherwise = go (Set.insert n seen) reported rest

-- | Fail-closed audit (See Note [W296 Symbol Uniqueness]):
-- 'Nothing' when every module-level name is bound at most once,
-- otherwise the refusal naming the first duplicated symbol.
auditSymbolUniqueness :: LlvmModule -> Maybe String
auditSymbolUniqueness m = case duplicateModuleSymbols m of
  [] -> Nothing
  (n : _) ->
    Just ("MstgToLlvm: duplicate module symbol: " ++ show n)

-- Note [GEP/PHI Shape Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- LLVM's verifier refuses @getelementptr@s with no indices, with a
-- non-integer index at any step, indexing past a scalar source
-- element, or with a @void@\/@label@\/@metadata@\/function source
-- element type, and refuses @phi@s of non-first-class type. The
-- predicates below are the single shape policy shared by the
-- lowering gate ('MstgToLlvmBitcode') and the bitcode writer
-- ('LlvmBitcodeWriter', which additionally keeps its stricter
-- constant-@i32@ struct-step rule for instruction GEPs; constant
-- GEPs are exempt from that rule in LLVM 21, see
-- Note [GEP Struct Indices] in the writer). Opaque @ptr@ as a GEP
-- source element type stays accepted: canonical lowering emits it
-- (the @argv@ lane) and LLVM 21 verifies it.

-- | GEP source element types LLVM accepts as a starting type.
gepSourceTypeOk :: LlvmType -> Bool
gepSourceTypeOk t = case t of
  TyVoid -> False
  TyLabel -> False
  TyMetadata -> False
  TyFun _ _ _ -> False
  _ -> True

-- | First-class types a @phi@ may carry.
phiTypeOk :: LlvmType -> Bool
phiTypeOk = gepSourceTypeOk

-- | Type of a constant GEP index ('Nothing' for null-like forms,
-- which carry no type of their own and so cannot type an index).
constGepIndexType :: LlvmConst -> Maybe LlvmType
constGepIndexType c = case c of
  ConstInt ty _ -> Just ty
  ConstFloat _ -> Just TyFloat
  ConstDouble _ -> Just TyDouble
  ConstBitCast dt _ -> Just dt
  ConstPtrToInt dt _ -> Just dt
  ConstIntToPtr dt _ -> Just dt
  ConstTrunc dt _ -> Just dt
  ConstGep _ _ _ _ -> Just TyPtr
  ConstGlobalAddr _ -> Just TyPtr
  ConstAdd a _ -> constGepIndexType a
  ConstSub a _ -> constGepIndexType a
  _ -> Nothing

-- | Constant-GEP well-formedness: non-empty integer indices that do
-- not step past a scalar element of an accepted source type. An
-- out-of-range struct field stops the walk (LLVM does not bound
-- constant struct steps), mirroring the writer's instruction rule.
constGepOk :: LlvmType -> [LlvmConst] -> Bool
constGepOk st idxs = case idxs of
  [] -> False
  -- The first index steps over @st@ itself (pointer arithmetic, any
  -- integer width); descent into elements starts at the second.
  (_ : rest) -> gepSourceTypeOk st && allInt idxs && goElem st rest
  where
    allInt [] = True
    allInt (c : cs) = case constGepIndexType c of
      Just (TyInt _) -> allInt cs
      _ -> False
    goElem _ [] = True
    goElem (TyStruct _ ets) (c : cs) = case c of
      ConstInt _ k -> case indexList ets (fromIntegral k) of
        Just t -> goElem t cs
        Nothing -> True
      _ -> True
    goElem (TyArray _ e) (_ : cs) = goElem e cs
    goElem (TyVector _ e) (_ : cs) = goElem e cs
    goElem _ (_ : _) = False

-- | Audit one emitted GEP\/PHI instruction shape (See
-- Note [GEP/PHI Shape Gate]): 'Nothing' when the shape is
-- well-formed, otherwise the fail-closed refusal naming it.
auditGepPhiInst :: LlvmInst -> Maybe String
auditGepPhiInst inst = case inst of
  IGetElementPtr _ st _ idxs
    | null idxs -> Just "MstgToLlvm: getelementptr with no indices"
    | not (gepSourceTypeOk st) ->
        Just ("MstgToLlvm: getelementptr source element type refused: "
          ++ show st)
    | otherwise -> Nothing
  IPhi ty _
    | phiTypeOk ty -> Nothing
    | otherwise -> Just ("MstgToLlvm: phi of non-first-class type refused: "
        ++ show ty)
  -- Note [W293 Call Arity Lane]: a call must supply exactly its
  -- prototype's fixed arity (variadic prototypes: at least the fixed
  -- prefix); the LLVM verifier rejects any other spelling, and the
  -- linter's Note [W293 Operand-Type Lanes] mirrors this gate.
  ICall _ _ ft _ args _
    | arityBad ft args ->
        Just ("MstgToLlvm: call arity disagrees with its function type: "
          ++ show ft ++ " with " ++ show (length args) ++ " args")
    | otherwise -> Nothing
  _ -> Nothing
  where
    arityBad :: LlvmType -> [LlvmValue] -> Bool
    arityBad ft args = case ft of
      TyFun _ ps va
        | va -> length args < length ps
        | otherwise -> length args /= length ps
      _ -> True

-- | Audit one emitted call against the site claims, the call class
-- and the foreign registry: 'Nothing' when the marker, class and
-- callee agree, otherwise the fail-closed refusal. This checks every
-- claim 'classifyTail' makes (marker validity mirrors the writer's
-- guaranteed-tail-call rules) plus the FFI parity rules (foreign
-- callees never carry @musttail@, unsafe foreign calls are always
-- plain, and foreign callees never present as direct calls).
auditTier3 :: TailSite -> CallClass -> [ForeignCall] -> LlvmInst -> Maybe String
auditTier3 site cc foreigns inst = case inst of
  ICall tk callCc ft callee args _
    | isForeignCallee callee && cc == CcDirect ->
        Just ("MstgToLlvm: foreign callee presented as a direct call: "
          ++ show callee)
    | isForeignCallee callee && callCc /= CCC ->
        Just ("MstgToLlvm: foreign callee must use ccc: " ++ show callee)
    | foreignArityMismatch callee (length args) ->
        Just ("MstgToLlvm: foreign callee arity disagrees with registry: "
          ++ show callee)
    | isForeignCallee callee && cc /= ffiCallClassOf callee ->
        Just ("MstgToLlvm: foreign callee call class disagrees with safety: "
          ++ show callee)
    | otherwise -> case ft of
        TyFun r ps va
          | tk == TailMustTail && va ->
              Just "MstgToLlvm: musttail call to a variadic function type"
          | tk == TailMustTail && callCc /= tsCallerCc site ->
              Just "MstgToLlvm: musttail call convention disagrees with caller"
          | tk == TailMustTail && r /= tsCallerRet site ->
              Just "MstgToLlvm: musttail return type disagrees with caller"
          | tk == TailMustTail && tsSpillsStack site ->
              Just "MstgToLlvm: musttail call crosses a caller-stack spill"
          | tk == TailMustTail && not (tsTailPos site) ->
              Just "MstgToLlvm: musttail call outside tail position"
          | tk == TailMustTail
            && (callCc /= tsCalleeCc site || not (tsProtoMatch site)) ->
              Just "MstgToLlvm: musttail without exact prototype agreement"
          | tk == TailMustTail && isForeignCallee callee ->
              Just ("MstgToLlvm: foreign callee must never carry musttail: "
                ++ show callee)
          | tk /= TailNone && isUnsafeCallee callee ->
              Just ("MstgToLlvm: unsafe foreign call must be plain: "
                ++ show callee)
          | isForeignCallee callee && foreignProtoMismatch callee r ps ->
              Just ("MstgToLlvm: foreign callee prototype disagrees with registry: "
                ++ show callee)
          | (va && length args < length ps)
              || (not va && length args /= length ps) ->
              Just ("MstgToLlvm: call arity disagrees with its function type: "
                ++ show callee)
          | otherwise -> Nothing
        _ -> Just "MstgToLlvm: call with a non-function type"
  _ -> Nothing
  where
    isForeignCallee :: LlvmValue -> Bool
    isForeignCallee (ValGlobal g) =
      any (\f -> fcLabel f == g) foreigns
    isForeignCallee _ = False
    isUnsafeCallee :: LlvmValue -> Bool
    isUnsafeCallee (ValGlobal g) =
      any (\f -> fcLabel f == g && fcSafety f == FfiUnsafe) foreigns
    isUnsafeCallee _ = False
    lookupForeign :: LlvmValue -> Maybe ForeignCall
    lookupForeign (ValGlobal g) =
      case filter (\f -> fcLabel f == g) foreigns of
        (f : _) -> Just f
        [] -> Nothing
    lookupForeign _ = Nothing
    ffiCallClassOf :: LlvmValue -> CallClass
    ffiCallClassOf callee = case lookupForeign callee of
      Just f -> ffiCallClass (fcSafety f)
      Nothing -> CcDirect
    foreignArityMismatch :: LlvmValue -> Int -> Bool
    foreignArityMismatch callee n = case lookupForeign callee of
      Just f -> n /= length (fcParams f)
      Nothing -> False
    foreignProtoMismatch :: LlvmValue -> LlvmType -> [LlvmType] -> Bool
    foreignProtoMismatch callee r ps = case lookupForeign callee of
      Just f -> fcRet f /= r || fcParams f /= ps
      Nothing -> False

-- Note [W267-07 ByteArray and Shift Validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @ByteArray#@ lane (See Note [ByteArray Buffers] in
-- @MstgToLlvmBitcode@) lowers @newByteArray#@ to a zeroed heap buffer
-- carrying its exact byte count, @writeInt8Array#@ to an @i8@ store
-- and @indexInt8Array#@ to an @i8@ load plus sign extension; boxed
-- multi-constructor ADTs (@Either@, lists) ride the ordinary tagged
-- object layout. This module pins the fail-closed policy layer for
-- that shape: 'byteArrayPrimopByName' is total (unknown spellings are
-- 'Nothing', never a silent default), mutable primops are exactly
-- the ones taking a @MutableByteArray#@, a requested byte-array size
-- must be non-negative when statically known, and -- the writer-side
-- half, 'auditShiftAndIntWidths' -- a constant shift amount must lie
-- in @[0, width)@ and every integer type width in the module must
-- lie in @[1, 16777216]@ (the writer's 'TyInt' bound). LLVM itself
-- verifies an overshift as poison, so without this audit corrupt
-- bitcode with a meaningless shift or a bogus type id would encode
-- cleanly and only fail (or silently mis-execute) downstream;
-- 'LlvmBitcodeWriter.encodeModule' runs the audit before emitting
-- any bytes.

-- Note [W277 Unboxed Sums and ByteArray Bulk Policy]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An unboxed sum @(# a | b #)@ reaches this backend with layout kind
-- @\"sum\"@, a constructor tag and a declared rep arity: the tag alone
-- selects the alternative, and every payload slot is a field of that
-- alternative. 'validateUnboxedSumLayout' is the fail-closed gate:
-- only the @\"sum\"@ kind, a non-negative tag and a payload count
-- equal to the declared arity lower; anything else refuses instead
-- of silently dropping the tag (a bare payload struct cannot be
-- distinguished by a tag switch). The @ByteArray#@ bulk lane
-- (@copyByteArray#@, @copyMutableByteArray#@, @copyAddrToByteArray#@,
-- @setByteArray#@, @compareByteArrays#@) and the byte index lane
-- (@indexWord8Array#@, plus the @indexByteArray#@ alias spelling)
-- ride the same exact-count buffers as the W267-07 lane (See Note
-- [W267-07 ByteArray and Shift Validation]): 'byteArrayPrimopArity'
-- pins each spelling's argument count (state token included) and
-- 'validateByteArrayPrimop' refuses unknown spellings and arity
-- drift before any instruction is emitted.
-- See Note [W277 Unboxed Sums and ByteArray Bulk Policy] at
-- 'validateUnboxedSumLayout' and 'validateByteArrayPrimop'.

-- | Validate one unboxed-sum constructor application (See Note
-- [W277 Unboxed Sums and ByteArray Bulk Policy]): kind @\"sum\"@,
-- non-negative tag, payload count equal to declared rep arity.
validateUnboxedSumLayout :: String -> Integer -> Integer -> Int -> Either String ()
validateUnboxedSumLayout kind tag arity payloadCount
  | kind /= "sum" =
      Left ("MstgToLlvm: unboxed sum layout kind is not sum: " ++ kind)
  | tag < 0 =
      Left ("MstgToLlvm: unboxed sum negative tag: " ++ show tag)
  | arity < 0 || toInteger payloadCount /= arity =
      Left ("MstgToLlvm: unboxed sum arity mismatch: declared "
        ++ show arity ++ ", applied to " ++ show payloadCount)
  | otherwise = Right ()

-- | Validate an unboxed-sum constructor tag against the declared
-- alternative count (See Note [W277 Unboxed Sums and ByteArray Bulk
-- Policy]): 'validateUnboxedSumLayout' pins kind, non-negativity and
-- payload arity, but a tag at or past the alternative count would
-- allocate an object no @switch@ arm can ever select -- a silent
-- unreachable constructor. Fail closed instead.
validateUnboxedSumTag :: Integer -> Integer -> Either String ()
validateUnboxedSumTag tag altCount
  | altCount <= 0 =
      Left ("MstgToLlvm: unboxed sum has no alternatives: " ++ show altCount)
  | tag < 0 || tag >= altCount =
      Left ("MstgToLlvm: unboxed sum tag out of range: " ++ show tag
        ++ " with " ++ show altCount ++ " alternatives")
  | otherwise = Right ()

-- Note [Fast Integer Flags Discipline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC machine arithmetic is defined modulo 2^width: @+#@, @*#@,
-- @plusWord#@ and friends wrap on overflow, shifts discard shifted-out
-- bits, and division is the truncating@quot@\\/@rem@ pair. LLVM's
-- @nsw@\\/@nuw@\\/@exact@ flags turn exactly those defined outcomes
-- into poison, so no GHC integer primop may ever carry one: the fast
-- lane is the plain width-polymorphic binop (one instruction, no
-- helper call), and 'intPrimopFlags' is the total table pinning that
-- answer per spelling. 'Nothing' refuses unknown spellings at the
-- policy layer instead of letting a new dispatch arm guess flags.
-- 'BitcodeLinter' independently refuses flag shapes LLVM rejects.
intPrimopFlags :: String -> Maybe [OverflowFlag]
intPrimopFlags name
  | name `elem` wrapping = Just []
  | otherwise = Nothing
  where
    wrapping =
      [ "+#", "-#", "*#", "quotInt#", "remInt#", "and#", "or#", "xor#"
      , "andI#", "orI#", "xorI#"
      , "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"
      , "plusWord#", "minusWord#", "timesWord#", "quotWord#", "remWord#"
      , "uncheckedShiftL#", "uncheckedShiftRL#"
      , "shiftL#", "shiftRL#"
      , "plusWord64#", "subWord64#", "timesWord64#", "quotWord64#"
      , "remWord64#", "and64#", "or64#", "xor64#"
      , "andInt64#", "orInt64#", "xorInt64#"
      , "andWord64#", "orWord64#", "xorWord64#"
      , "uncheckedShiftL64#", "uncheckedShiftRL64#"
      , "plusInt64#", "subInt64#", "timesInt64#", "quotInt64#"
      , "remInt64#"
      , "uncheckedIShiftL64#", "uncheckedIShiftRA64#", "uncheckedIShiftRL64#"
      , "plusWord32#", "minusWord32#", "subWord32#", "timesWord32#", "quotWord32#"
      , "remWord32#"
      , "uncheckedShiftL32#", "uncheckedShiftRL32#"
      , "plusInt32#", "timesInt32#", "quotInt32#", "remInt32#"
      , "uncheckedIShiftL32#", "uncheckedIShiftRA32#", "uncheckedIShiftRL32#"
      , "plusInt16#", "timesInt16#", "quotInt16#", "remInt16#"
      , "plusWord16#", "minusWord16#", "timesWord16#", "andWord16#"
      , "orWord16#", "xorWord16#", "quotWord16#", "remWord16#"
      , "plusInt8#", "timesInt8#", "quotInt8#", "remInt8#"
      , "plusWord8#", "timesWord8#", "andWord8#", "orWord8#", "xorWord8#"
      , "quotWord8#", "remWord8#"
      ]

-- | The @ByteArray#@ primops this lane lowers (See Note
-- [W267-07 ByteArray and Shift Validation]).
data ByteArrayPrimop
  = BaNew
  | BaWriteInt8
  | BaIndexInt8
  | BaFreeze
  | BaSizeOf
  | BaGetSizeOfMutable
  | BaContents
  | BaMutableContents
  | BaIndexWord8
  | BaIndexByteArray
  | BaCopy
  | BaCopyMutable
  | BaCopyAddrToByteArray
  | BaSet
  | BaCompare
  | BaSizeOfMutable
  | BaWriteWord64
  | BaIndexWord64
  | BaReadWord64
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Classify a primop spelling; 'Nothing' for any other primop.
byteArrayPrimopByName :: String -> Maybe ByteArrayPrimop
byteArrayPrimopByName "newByteArray#" = Just BaNew
byteArrayPrimopByName "writeInt8Array#" = Just BaWriteInt8
byteArrayPrimopByName "indexInt8Array#" = Just BaIndexInt8
byteArrayPrimopByName "unsafeFreezeByteArray#" = Just BaFreeze
byteArrayPrimopByName "sizeofByteArray#" = Just BaSizeOf
byteArrayPrimopByName "sizeofMutableByteArray#" = Just BaSizeOfMutable
byteArrayPrimopByName "getSizeofMutableByteArray#" = Just BaGetSizeOfMutable
byteArrayPrimopByName "byteArrayContents#" = Just BaContents
byteArrayPrimopByName "mutableByteArrayContents#" = Just BaMutableContents
byteArrayPrimopByName "indexWord8Array#" = Just BaIndexWord8
byteArrayPrimopByName "indexByteArray#" = Just BaIndexByteArray
byteArrayPrimopByName "copyByteArray#" = Just BaCopy
byteArrayPrimopByName "copyMutableByteArray#" = Just BaCopyMutable
byteArrayPrimopByName "copyAddrToByteArray#" = Just BaCopyAddrToByteArray
byteArrayPrimopByName "setByteArray#" = Just BaSet
byteArrayPrimopByName "compareByteArrays#" = Just BaCompare
byteArrayPrimopByName "writeWord64Array#" = Just BaWriteWord64
byteArrayPrimopByName "indexWord64Array#" = Just BaIndexWord64
byteArrayPrimopByName "readWord64Array#" = Just BaReadWord64
byteArrayPrimopByName _ = Nothing

-- | Argument count (state token included where the primop is
-- effectful) pinned per spelling (See Note [W277 Unboxed Sums and
-- ByteArray Bulk Policy]).
byteArrayPrimopArity :: ByteArrayPrimop -> Int
byteArrayPrimopArity BaNew = 2
byteArrayPrimopArity BaWriteInt8 = 4
byteArrayPrimopArity BaIndexInt8 = 2
byteArrayPrimopArity BaFreeze = 2
byteArrayPrimopArity BaSizeOf = 1
byteArrayPrimopArity BaGetSizeOfMutable = 1
byteArrayPrimopArity BaContents = 1
byteArrayPrimopArity BaMutableContents = 1
byteArrayPrimopArity BaIndexWord8 = 2
byteArrayPrimopArity BaIndexByteArray = 2
byteArrayPrimopArity BaCopy = 6
byteArrayPrimopArity BaCopyMutable = 6
byteArrayPrimopArity BaCopyAddrToByteArray = 5
byteArrayPrimopArity BaSet = 5
byteArrayPrimopArity BaCompare = 5
byteArrayPrimopArity BaSizeOfMutable = 1
byteArrayPrimopArity BaWriteWord64 = 4
byteArrayPrimopArity BaIndexWord64 = 2
byteArrayPrimopArity BaReadWord64 = 3

-- | Fail closed on an unknown @ByteArray#@ spelling or an argument
-- count drift (See Note [W277 Unboxed Sums and ByteArray Bulk
-- Policy]).
validateByteArrayPrimop :: String -> Int -> Either String ()
validateByteArrayPrimop name argc = case byteArrayPrimopByName name of
  Nothing ->
    Left ("MstgToLlvm: unknown ByteArray# primop: " ++ name)
  Just ba
    | byteArrayPrimopArity ba == argc -> Right ()
    | otherwise ->
        Left ("MstgToLlvm: ByteArray# primop " ++ name ++ " needs "
          ++ show (byteArrayPrimopArity ba) ++ " args, got " ++ show argc)

-- | Whether the primop mutates a @MutableByteArray#@.
isMutableByteArrayPrimop :: ByteArrayPrimop -> Bool
isMutableByteArrayPrimop BaNew = True
isMutableByteArrayPrimop BaWriteInt8 = True
isMutableByteArrayPrimop BaFreeze = True
isMutableByteArrayPrimop BaIndexInt8 = False
isMutableByteArrayPrimop BaSizeOf = False
isMutableByteArrayPrimop BaGetSizeOfMutable = False
isMutableByteArrayPrimop BaContents = False
isMutableByteArrayPrimop BaMutableContents = True
isMutableByteArrayPrimop BaIndexWord8 = False
isMutableByteArrayPrimop BaIndexByteArray = False
isMutableByteArrayPrimop BaCopy = True
isMutableByteArrayPrimop BaCopyMutable = True
isMutableByteArrayPrimop BaCopyAddrToByteArray = True
isMutableByteArrayPrimop BaSet = True
isMutableByteArrayPrimop BaCompare = False
isMutableByteArrayPrimop BaSizeOfMutable = False
isMutableByteArrayPrimop BaWriteWord64 = True
isMutableByteArrayPrimop BaIndexWord64 = False
isMutableByteArrayPrimop BaReadWord64 = False

-- | A statically known @newByteArray#@ byte count must be
-- non-negative; negative sizes refuse instead of truncating to a
-- huge allocation request.
validateByteArraySize :: Integer -> Either String ()
validateByteArraySize n
  | n >= 0 = Right ()
  | otherwise = Left ("MstgToLlvm: newByteArray# negative size: " ++ show n)

-- | A constant shift amount must lie in @[0, width)@ for an
-- integer type of the given width, and the width itself must be a
-- valid integer width (See Note [W267-07 ByteArray and Shift
-- Validation]).
validateShiftAmount :: Int -> Integer -> Either String ()
validateShiftAmount width amount
  | width < 1 || width > 16777216 =
      Left ("MstgToLlvm: shift on invalid integer width: " ++ show width)
  | amount < 0 || amount >= toInteger width =
      Left ("MstgToLlvm: shift amount out of range: " ++ show amount
        ++ " for i" ++ show width)
  | otherwise = Right ()

-- | Fail-closed audit over a whole module: every integer type width
-- in global, alias and function signatures must be in
-- @[1, 16777216]@, every pointer address space must be
-- non-negative, and every constant shift (@shl@\/@lshr@\/@ashr@ with
-- a literal amount) must satisfy 'validateShiftAmount'. 'Nothing'
-- when the module is clean.
auditShiftAndIntWidths :: LlvmModule -> Maybe String
auditShiftAndIntWidths m =
  firstJust [ auditType (globType g) | g <- modGlobals m ]
  `orElse` firstJust [ auditType (aliasType a) | a <- modAliases m ]
  `orElse` firstJust (concatMap auditFunc (modFuncs m))
  where
    orElse (Just e) _ = Just e
    orElse Nothing other = other
    firstJust [] = Nothing
    firstJust (Just e : _) = Just e
    firstJust (Nothing : rest) = firstJust rest
    auditType :: LlvmType -> Maybe String
    auditType t = case t of
      TyInt n
        | n >= 1 && n <= 16777216 -> Nothing
        | otherwise -> Just ("MstgToLlvm: integer width out of range: " ++ show n)
      TyPtrAddr a
        | a >= 0 -> Nothing
        | otherwise -> Just ("MstgToLlvm: negative pointer address space: " ++ show a)
      TyArray _ e -> auditType e
      TyVector _ e -> auditType e
      TyStruct _ es -> firstJust (map auditType es)
      TyFun r ps _ -> firstJust (auditType r : map auditType ps)
      TyVoid -> Nothing
      TyFloat -> Nothing
      TyDouble -> Nothing
      TyPtr -> Nothing
      TyLabel -> Nothing
      TyMetadata -> Nothing
    auditFunc :: LlvmFunc -> [Maybe String]
    auditFunc f = auditType (funRetType f)
      : [ auditType t | (t, _) <- funParams f ]
      ++ [ auditInst f inst
         | blk <- maybe [] id (funBody f)
         , inst <- blockInsts blk
         ]
    auditInst :: LlvmFunc -> LlvmInst -> Maybe String
    auditInst _ inst = case inst of
      IBinop op _ (TyInt w) _ amount
        | isShiftOp op -> case amount of
            ValConst (ConstInt _ n) ->
              either Just (\() -> Nothing) (validateShiftAmount w n)
            ValConstTy _ (ConstInt _ n) ->
              either Just (\() -> Nothing) (validateShiftAmount w n)
            _ -> Nothing
        | otherwise -> Nothing
      IBinop _ _ ty _ _ -> auditType ty
      _ -> Nothing
    isShiftOp :: Binop -> Bool
    isShiftOp BShl = True
    isShiftOp BLShr = True
    isShiftOp BAShr = True
    isShiftOp _ = False

-- Note [W268 Float/Wide/Tail Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgToLlvmBitcode' already lowers @Float#@\/@Double#@ arithmetic,
-- fixed-width @Int64#@\/@Word64#@ ops and guaranteed tail calls; this
-- section pins the fail-closed policy layer for that lane in one
-- auditable place (mirroring Note [W267-07 ByteArray and Shift
-- Validation]): 'floatPrimopByName'\/'widePrimopByName' classify the
-- GHC 9.14 spellings (wordish @plusFloat#@ plus canonical symbolic
-- @+##@ family), the @lower*@ emitters refuse lane\/operator
-- mismatches instead of growing a silent default, and
-- 'auditFloatWideTail' -- run by 'LlvmBitcodeWriter.encodeModule'
-- before any bytes are emitted -- refuses a float binop on an
-- integer lane (or an integer binop on a float lane), an ordered
-- comparison on the wrong lane, a trunc\/extend to the wrong float
-- lane, and a @musttail@ call that is variadic, crosses calling
-- conventions\/prototypes, or is not immediately followed by the
-- @ret@ that carries it. LLVM's verifier rejects all of these too,
-- but only after corrupt bitcode has been written; the audit refuses
-- at encode time, deterministically.
--
-- | One IEEE floating-point primop shape at a pinned lane.
data FloatPrimop
  = FpBinop !Binop
  | FpNegate
  | FpCmp !FCmpPred
  deriving (Eq, Show)

fpTable :: [(String, LlvmType, FloatPrimop)]
fpTable =
  [ ("plusFloat#", TyFloat, FpBinop BFAdd)
  , ("minusFloat#", TyFloat, FpBinop BFSub)
  , ("timesFloat#", TyFloat, FpBinop BFMul)
  , ("divideFloat#", TyFloat, FpBinop BFDiv)
  , ("negateFloat#", TyFloat, FpNegate)
  , ("eqFloat#", TyFloat, FpCmp FCmpOeq)
  , ("neFloat#", TyFloat, FpCmp FCmpUne)
  , ("ltFloat#", TyFloat, FpCmp FCmpOlt)
  , ("leFloat#", TyFloat, FpCmp FCmpOle)
  , ("gtFloat#", TyFloat, FpCmp FCmpOgt)
  , ("geFloat#", TyFloat, FpCmp FCmpOge)
  , ("plusDouble#", TyDouble, FpBinop BFAdd)
  , ("minusDouble#", TyDouble, FpBinop BFSub)
  , ("timesDouble#", TyDouble, FpBinop BFMul)
  , ("divideDouble#", TyDouble, FpBinop BFDiv)
  , ("negateDouble#", TyDouble, FpNegate)
  , ("eqDouble#", TyDouble, FpCmp FCmpOeq)
  , ("neDouble#", TyDouble, FpCmp FCmpUne)
  , ("ltDouble#", TyDouble, FpCmp FCmpOlt)
  , ("leDouble#", TyDouble, FpCmp FCmpOle)
  , ("gtDouble#", TyDouble, FpCmp FCmpOgt)
  , ("geDouble#", TyDouble, FpCmp FCmpOge)
  , ("+##", TyDouble, FpBinop BFAdd)
  , ("-##", TyDouble, FpBinop BFSub)
  , ("*##", TyDouble, FpBinop BFMul)
  , ("/##", TyDouble, FpBinop BFDiv)
  , ("==##", TyDouble, FpCmp FCmpOeq)
  , ("/=##", TyDouble, FpCmp FCmpUne)
  , ("<##", TyDouble, FpCmp FCmpOlt)
  , ("<=##", TyDouble, FpCmp FCmpOle)
  , (">##", TyDouble, FpCmp FCmpOgt)
  , (">=##", TyDouble, FpCmp FCmpOge)
  ]

-- | Classify a floating-point primop spelling with its lane;
-- 'Nothing' for any other primop (never a silent default).
floatPrimopByName :: String -> Maybe (LlvmType, FloatPrimop)
floatPrimopByName name = lookup name [ (n, (t, p)) | (n, t, p) <- fpTable ]

isFloatLaneType :: LlvmType -> Bool
isFloatLaneType t = case t of
  TyFloat -> True
  TyDouble -> True
  TyVector _ e -> isFloatLaneType e
  _ -> False

isFloatBinop :: Binop -> Bool
isFloatBinop op = case op of
  BFAdd -> True
  BFSub -> True
  BFMul -> True
  BFDiv -> True
  BFRem -> True
  _ -> False

isIntBinop :: Binop -> Bool
isIntBinop op = case op of
  BAdd -> True
  BSub -> True
  BMul -> True
  BUDiv -> True
  BSDiv -> True
  BURem -> True
  BSRem -> True
  BShl -> True
  BLShr -> True
  BAShr -> True
  BAnd -> True
  BOr -> True
  BXor -> True
  _ -> False

floatLaneRefusal :: String -> LlvmType -> Either String ()
floatLaneRefusal what ty
  | isFloatLaneType ty = Right ()
  | otherwise = Left ("MstgToLlvm: " ++ what ++ " on non-float type: " ++ show ty)

-- | Lower one float\/double binary op, failing closed when the
-- operator is not a float binop or the lane is not @float@\/@double@.
lowerFloatBinop :: Binop -> LlvmType -> LlvmValue -> LlvmValue -> Either String LlvmInst
lowerFloatBinop op ty a b
  | not (isFloatBinop op) =
      Left ("MstgToLlvm: non-float binop lowered as float: " ++ show op)
  | otherwise = case floatLaneRefusal "float binop" ty of
      Left e -> Left e
      Right () -> Right (IBinop op [] ty a b)

-- | Lower @fneg@ at a float\/double lane.
lowerFloatNegate :: LlvmType -> LlvmValue -> Either String LlvmInst
lowerFloatNegate ty a = case floatLaneRefusal "fneg" ty of
  Left e -> Left e
  Right () -> Right (IFNeg ty a)

-- | Lower an ordered float comparison at a float\/double lane.
lowerFloatCmp :: FCmpPred -> LlvmType -> LlvmValue -> LlvmValue -> Either String LlvmInst
lowerFloatCmp fpred ty a b = case floatLaneRefusal "fcmp" ty of
  Left e -> Left e
  Right () -> Right (FCmp fpred ty a b)

-- | One fixed-width 64-bit primop shape (lane pinned to @i64@).
data WidePrimop
  = WBinop !Binop
  | WNegate
  | WNot
  | WCmp !ICmpPred
  deriving (Eq, Show)

wideTable :: [(String, WidePrimop)]
wideTable =
  [ ("plusInt64#", WBinop BAdd), ("subInt64#", WBinop BSub)
  , ("timesInt64#", WBinop BMul), ("quotInt64#", WBinop BSDiv)
  , ("remInt64#", WBinop BSRem), ("negateInt64#", WNegate)
  , ("andInt64#", WBinop BAnd), ("orInt64#", WBinop BOr)
  , ("xorInt64#", WBinop BXor), ("notInt64#", WNot)
  , ("eqInt64#", WCmp ICmpEq), ("neInt64#", WCmp ICmpNe)
  , ("ltInt64#", WCmp ICmpSlt), ("leInt64#", WCmp ICmpSle)
  , ("gtInt64#", WCmp ICmpSgt), ("geInt64#", WCmp ICmpSge)
  , ("plusWord64#", WBinop BAdd), ("subWord64#", WBinop BSub)
  , ("timesWord64#", WBinop BMul), ("quotWord64#", WBinop BUDiv)
  , ("remWord64#", WBinop BURem), ("andWord64#", WBinop BAnd)
  , ("orWord64#", WBinop BOr), ("xorWord64#", WBinop BXor)
  , ("notWord64#", WNot)
  , ("eqWord64#", WCmp ICmpEq), ("neWord64#", WCmp ICmpNe)
  , ("ltWord64#", WCmp ICmpUlt), ("leWord64#", WCmp ICmpUle)
  , ("gtWord64#", WCmp ICmpUgt), ("geWord64#", WCmp ICmpUge)
  , ("uncheckedShiftL64#", WBinop BShl)
  , ("uncheckedShiftRL64#", WBinop BLShr)
  , ("uncheckedIShiftL64#", WBinop BShl)
  , ("uncheckedIShiftRA64#", WBinop BAShr)
  , ("uncheckedIShiftRL64#", WBinop BLShr)
  -- The @Word64#@ bitwise spellings GHC 9.14 actually emits for the
  -- @Bits@ instances (the @Int64#@ instance reaches them through
  -- @int64ToWord64#@): same two's-complement lane, 'WBinop' like the
  -- @andInt64#@ aliases above (See Note [W272 Wide Switch Jump Tables]).
  , ("and64#", WBinop BAnd), ("or64#", WBinop BOr)
  , ("xor64#", WBinop BXor), ("not64#", WNot)
  ]

-- | Classify a @Int64#@\/@Word64#@ primop spelling; 'Nothing' for
-- any other primop.
widePrimopByName :: String -> Maybe WidePrimop
widePrimopByName = (`lookup` wideTable)

-- | Lower one @i64@ binary op, failing closed on float operators.
lowerWideBinop :: Binop -> LlvmValue -> LlvmValue -> Either String LlvmInst
lowerWideBinop op a b
  | isFloatBinop op =
      Left ("MstgToLlvm: float binop lowered on i64 lane: " ++ show op)
  | isIntBinop op = Right (IBinop op [] (TyInt 64) a b)
  | otherwise = Left ("MstgToLlvm: unknown wide binop: " ++ show op)

-- | Lower one @i64@ comparison.
lowerWideCmp :: ICmpPred -> LlvmValue -> LlvmValue -> Either String LlvmInst
lowerWideCmp ipred a b = Right (ICmp ipred (TyInt 64) a b)

-- | Lower @negateInt64#@ as @sub 0 x@ on @i64@ (two's-complement
-- negation).
lowerWideNegate :: LlvmValue -> LlvmInst
lowerWideNegate a =
  IBinop BSub [] (TyInt 64) (ValConst (ConstInt (TyInt 64) 0)) a

-- | Lower @notInt64#@\/@notWord64#@ as @xor -1 x@ on @i64@.
lowerWideNot :: LlvmValue -> LlvmInst
lowerWideNot a =
  IBinop BXor [] (TyInt 64) (ValConst (ConstInt (TyInt 64) (-1))) a

-- Note [W276 Tag Primop Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgToLlvmBitcode' already lowers @tagToEnum#@ (@add@ 1: GHC
-- 0-based tag to the backend's 1-based constructor tag, See Note
-- [tagToEnum 1-based data tags] there) and @dataToTag#@\/
-- @dataToTagSmall#@\/@dataToTagLarge#@ (@sub@ 1, the mirror lane);
-- this section pins that offset policy in one auditable place, like
-- the float\/wide tables above: 'tagPrimopByName' classifies only
-- the four GHC spellings, 'validateTagPrimop' fails closed on any
-- other name or arity but one, and 'lowerTagPrimop' emits the pinned
-- @i64@ offset instruction (the bitcode lowering calls it, so the
-- policy and the emission cannot drift).

-- | One constructor-tag primop shape (all take exactly one operand).
data TagPrimop
  = TagToEnum
  | DataToTag
  | DataToTagSmall
  | DataToTagLarge
  deriving (Eq, Show)

-- | Classify a tag primop spelling; 'Nothing' for any other primop
-- (never a silent default).
tagPrimopByName :: String -> Maybe TagPrimop
tagPrimopByName "tagToEnum#" = Just TagToEnum
tagPrimopByName "dataToTag#" = Just DataToTag
tagPrimopByName "dataToTagSmall#" = Just DataToTagSmall
tagPrimopByName "dataToTagLarge#" = Just DataToTagLarge
tagPrimopByName _ = Nothing

-- | Every tag primop takes exactly one operand (@Int#@ tag in,
-- constructor out, or constructor in, @Int#@ tag out).
tagPrimopArity :: TagPrimop -> Int
tagPrimopArity _ = 1

-- | Fail-closed arity check for a tag primop spelling: unknown
-- names and any arity but one refuse.
validateTagPrimop :: String -> Int -> Either String ()
validateTagPrimop name nargs = case tagPrimopByName name of
  Nothing -> Left ("MstgToLlvm: unknown tag primop: " ++ name)
  Just primop
    | nargs == tagPrimopArity primop -> Right ()
    | otherwise -> Left ("MstgToLlvm: " ++ name ++ " needs "
        ++ show (tagPrimopArity primop) ++ " arg, got " ++ show nargs)

-- | Lower the tag offset on the @i64@ lane: @tagToEnum#@ adds one
-- (0-based GHC tag to 1-based stored tag), @dataToTag#@ family
-- subtracts one. Unknown spellings refuse.
lowerTagPrimop :: String -> LlvmValue -> Either String LlvmInst
lowerTagPrimop name val = case tagPrimopByName name of
  Just TagToEnum ->
    Right (IBinop BAdd [] (TyInt 64) val (ValConst (ConstInt (TyInt 64) 1)))
  Just _ ->
    Right (IBinop BSub [] (TyInt 64) val (ValConst (ConstInt (TyInt 64) 1)))
  Nothing -> Left ("MstgToLlvm: unknown tag primop: " ++ name)

-- Note [W272 Wide Switch Jump Tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An integer @PrimAlt@ case (the @Int64#@\/@Word64#@ literal matches a
-- real program produces, and every constructor-tag dispatch) lowers
-- to one LLVM @switch@ jump table ('ISwitch'): 'lowerSwitchJumpTable'
-- is the fail-closed emitter both lowering lanes mirror, and
-- 'auditSwitchCases' -- reached from 'auditFloatWideTail' at encode
-- time -- refuses the corrupt shapes the external verifier would
-- otherwise be the first to see: a non-integer selector type (LLVM
-- @switch@ accepts only integer selectors; a float\/pointer selector
-- is invalid IR), a case constant that is not an integer of the
-- selector type, a case value outside the selector width's range
-- @[-2^(w-1), 2^w)@ (values are compared modulo @2^w@, so @-1@ and
-- @2^w - 1@ are the same case and collide), a duplicated case value
-- after that normalisation, or an empty default\/case target block.
-- Zero cases (a default-only switch) is valid and accepted.
-- See 'MstgToLlvmBitcode.emitPrimAltDispatch'.

-- | Validate one switch jump table: selector type, default target
-- and every case constant\/target. 'Nothing' when clean.
auditSwitchCases :: LlvmType -> String -> [(LlvmConst, String)] -> Maybe String
auditSwitchCases ty defBlock cases
  | null defBlock =
      Just "MstgToLlvm: switch with an empty default target block"
  | otherwise = case ty of
      TyInt w
        | w > 0 -> go w [] cases
        | otherwise -> Just
            ("MstgToLlvm: switch selector has invalid width: " ++ show ty)
      _ -> Just ("MstgToLlvm: switch selector is not an integer type: "
        ++ show ty)
  where
    go _ _ [] = Nothing
    go w seen ((c, blk) : rest) = case c of
      ConstInt ct v
        | ct /= ty -> Just ("MstgToLlvm: switch case type " ++ show ct
            ++ " disagrees with selector type " ++ show ty)
        | null blk -> Just "MstgToLlvm: switch case with an empty target block"
        | v < negate (2 ^ (w - 1)) || v >= 2 ^ w -> Just
            ("MstgToLlvm: switch case value out of range for " ++ show ty
              ++ ": " ++ show v)
        | nv `elem` seen -> Just
            ("MstgToLlvm: duplicate switch case value for " ++ show ty
              ++ ": " ++ show v)
        | otherwise -> go w (nv : seen) rest
        where
          nv = v `mod` (2 ^ w)
      _ -> Just ("MstgToLlvm: switch case is not an integer constant: "
        ++ show c)

-- | Lower one validated integer switch jump table, failing closed
-- on every corrupt shape 'auditSwitchCases' names.
lowerSwitchJumpTable :: LlvmType -> LlvmValue -> String -> [(LlvmConst, String)] -> Either String LlvmInst
lowerSwitchJumpTable ty key defBlock cases =
  case auditSwitchCases ty defBlock cases of
    Just e -> Left e
    Nothing -> Right (ISwitch ty key defBlock cases)

-- | Lower a guaranteed tail-call sequence: the @musttail@ call
-- immediately followed by the @ret@ carrying its result
-- (@resultTmp@ is the call's result index). Fails closed unless
-- 'classifyTail' grades the site @musttail@, the callee prototype
-- is exactly the caller prototype (return and parameters), the
-- call is non-variadic, and 'auditTier3' accepts the call.
lowerMustTailSeq :: TailSite -> LlvmType -> LlvmValue -> [LlvmValue] -> Int -> Either String [LlvmInst]
lowerMustTailSeq site ft callee args resultTmp
  | classifyTail site /= TailMustTail =
      Left "MstgToLlvm: tail site does not grade musttail"
  | otherwise = case ft of
      TyFun ret params vararg
        | vararg ->
            Left "MstgToLlvm: musttail call to a variadic function type"
        | ret /= tsCallerRet site ->
            Left "MstgToLlvm: musttail return type disagrees with caller"
        | length args /= length params ->
            Left ("MstgToLlvm: musttail arity disagrees: prototype needs "
              ++ show (length params) ++ " args, got " ++ show (length args))
        | otherwise -> case auditTier3 site CcDirect [] call of
            Just e -> Left e
            Nothing -> Right [call, IRet (Just (ret, ValTmp resultTmp))]
        where
          calleeCc = tsCalleeCc site
          call = ICall TailMustTail calleeCc ft callee args []
      _ -> Left "MstgToLlvm: musttail call with a non-function type"

-- | Fail-closed audit over a whole module (See Note [W268
-- Float\/Wide\/Tail Parity]): float binops only on float lanes,
-- integer binops only on integer lanes, @fneg@\/@fcmp@ only on float
-- lanes, @icmp@ never on a float lane, @fptrunc@\/@fpext@ only to
-- their pinned lanes, every switch jump table valid
-- ('auditSwitchCases', See Note [W272 Wide Switch Jump Tables]), and
-- every @musttail@ call non-variadic,
-- same-convention, exact-caller-prototype and immediately followed
-- by the carrying @ret@ in the same block. 'Nothing' when clean.
auditFloatWideTail :: LlvmModule -> Maybe String
auditFloatWideTail m = case auditSimd128 m of
  Just e -> Just e
  Nothing -> goFuncs (modFuncs m)
  where
    goFuncs [] = Nothing
    goFuncs (f : rest) = case auditFunc f of
      Just e -> Just e
      Nothing -> goFuncs rest
    auditFunc f = case funBody f of
      Nothing -> Nothing
      Just blocks -> firstJustMay (goBlocks 0 blocks)
      where
        goBlocks _ [] = []
        goBlocks rid (blk : rest) =
          auditBlock f rid blk
            : goBlocks (rid + length (filter producesResult (blockInsts blk))) rest
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditBlock f rid blk = goInsts rid (blockInsts blk)
      where
        goInsts _ [] = Nothing
        goInsts r (inst : rest) = case auditInst f r inst rest of
          Just e -> Just e
          Nothing -> goInsts (if producesResult inst then r + 1 else r) rest
    auditInst f rid inst rest = case inst of
      IBinop op _ ty _ _
        | isFloatBinop op ->
            if isFloatLaneType ty
              then Nothing
              else Just ("MstgToLlvm: float binop " ++ show op
                ++ " on non-float type: " ++ show ty)
        | isIntBinop op ->
            if isIntLaneTy ty
              then Nothing
              else Just ("MstgToLlvm: integer binop " ++ show op
                ++ " on non-integer type: " ++ show ty)
        | otherwise -> Nothing
      IFNeg ty _ ->
        if isFloatLaneType ty
          then Nothing
          else Just ("MstgToLlvm: fneg on non-float type: " ++ show ty)
      FCmp _ ty _ _ ->
        if isFloatLaneType ty
          then Nothing
          else Just ("MstgToLlvm: fcmp on non-float type: " ++ show ty)
      ICmp _ ty _ _ ->
        if isFloatLaneType ty
          then Just ("MstgToLlvm: icmp on float type: " ++ show ty)
          else Nothing
      ICast CFPTrunc _ dest ->
        if elemTy dest == TyFloat
          then Nothing
          else Just ("MstgToLlvm: fptrunc must target float, got: " ++ show dest)
      ICast CFPExt _ dest ->
        if elemTy dest == TyDouble
          then Nothing
          else Just ("MstgToLlvm: fpext must target double, got: " ++ show dest)
      ICast _ _ _ -> Nothing
      ISwitch ty _ defBlock cases -> auditSwitchCases ty defBlock cases
      ICall TailMustTail cc ft _ args _ ->
        auditMustTail f rid cc ft args rest
      ICall _ _ _ _ _ _ -> Nothing
      _ -> Nothing
    elemTy (TyVector _ e) = e
    elemTy t = t
    isIntLaneTy (TyInt _) = True
    isIntLaneTy (TyVector _ (TyInt _)) = True
    isIntLaneTy _ = False
    auditMustTail f rid cc ft args rest = case ft of
      TyFun ret params vararg
        | vararg ->
            Just "MstgToLlvm: musttail call to a variadic function type"
        | cc /= funCallConv f ->
            Just "MstgToLlvm: musttail call convention disagrees with caller"
        | ret /= funRetType f ->
            Just "MstgToLlvm: musttail return type disagrees with caller"
        | params /= map fst (funParams f) ->
            Just "MstgToLlvm: musttail prototype disagrees with caller"
        | length args /= length params ->
            Just "MstgToLlvm: musttail arity disagrees with prototype"
        | otherwise -> case rest of
            -- See Note [W289 Musttail Void and Ret-Type
            -- Discipline]: a @void@ jump is carried by @ret void@
            -- only; a valued @ret@ after a @void@ call refuses by
            -- lane, not by type equality with @void@.
            (IRet Nothing : _)
              | ret == TyVoid -> Nothing
              | otherwise ->
                  Just "MstgToLlvm: musttail non-void call followed by ret void"
            (IRet (Just (rTy, v)) : _)
              | ret == TyVoid ->
                  Just "MstgToLlvm: musttail void call followed by valued ret"
              | rTy /= ret ->
                  Just "MstgToLlvm: musttail ret type disagrees with call"
              | v == ValTmp rid -> Nothing
              | otherwise ->
                  Just "MstgToLlvm: musttail call not followed by carrying ret"
            -- See Note [W291 Musttail Bitcast Lane and Carried
            -- Identity]: one bitcast to the call's return type may
            -- carry the result instead (consuming this call's
            -- temporary, with the ret carrying the bitcast's); the
            -- bitcast does not rescue a mismatched return type.
            -- Mirrors 'carriesRet' above and 'BitcodeLinter'.
            (ICast CBitCast arg dest : IRet (Just (rTy, v)) : _)
              | ret == TyVoid ->
                  Just "MstgToLlvm: musttail call not followed by carrying ret"
              | dest /= ret || rTy /= dest ->
                  Just "MstgToLlvm: musttail ret type disagrees with call"
              | arg == ValTmp rid && v == ValTmp (rid + 1) -> Nothing
              | otherwise ->
                  Just "MstgToLlvm: musttail call not followed by carrying ret"
            (ICast CBitCast _ _ : IRet Nothing : _)
              | ret == TyVoid ->
                  Just "MstgToLlvm: musttail call not followed by carrying ret"
              | otherwise ->
                  Just "MstgToLlvm: musttail non-void call followed by ret void"
            _ -> Just "MstgToLlvm: musttail call not followed by carrying ret"
      _ -> Just "MstgToLlvm: musttail call with a non-function type"

-- Note [W269 CString/Addr, PAP and IORef Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The bitcode lowering already materializes string literals as
-- internal constant @[N+1 x i8]@ globals ('internString'), unpacks
-- them through the @GHC.Internal.CString@ family, applies heap
-- closure objects through per-code @<code>.apply@ trampolines
-- ('emitApplyTramp'), and sequences @MutVar#@ cells (the primop lane
-- under @IORef@) as plain loads\/stores with the @State#@ token
-- erased. This section pins the fail-closed policy layer for those
-- three lanes in one auditable home (mirroring Note [W268
-- Float\/Wide\/Tail Parity]): total primop classification tables,
-- the small emitters the lowering mirrors (CString global and
-- first-byte pointer, indirect PAP\/closure call, MutVar load\/store),
-- and 'auditCStringPapIORef' -- run by
-- 'LlvmBitcodeWriter.encodeModule' before any bytes are emitted --
-- which refuses a CString global with an interior NUL byte, a
-- length\/type disagreement or a mutable binding, a @.apply@
-- trampoline whose return type drifts from its base code function,
-- a call to a trampoline whose prototype drifts from the trampoline
-- declaration, and a load\/store of a non-value type (the corrupt
-- shapes a hand-built or bit-rotted module would otherwise encode
-- cleanly and only the external verifier could refuse).

-- | One @CString@ unpacking primop shape.
data CStringPrimop
  = CsUnpack
  | CsUnpackUtf8
  | CsUnpackAppend
  | CsUnpackAppendUtf8
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Classify a @CString@ primop spelling; 'Nothing' for any other.
cstringPrimopByName :: String -> Maybe CStringPrimop
cstringPrimopByName "unpackCString#" = Just CsUnpack
cstringPrimopByName "unpackCStringUtf8#" = Just CsUnpackUtf8
cstringPrimopByName "unpackAppendCString#" = Just CsUnpackAppend
cstringPrimopByName "unpackAppendCStringUtf8#" = Just CsUnpackAppendUtf8
cstringPrimopByName _ = Nothing

-- | Whether the primop decodes UTF-8 (versus Latin-1 bytes).
cstringIsUtf8 :: CStringPrimop -> Bool
cstringIsUtf8 CsUnpackUtf8 = True
cstringIsUtf8 CsUnpackAppendUtf8 = True
cstringIsUtf8 _ = False

-- | One raw @Addr#@ primop shape this lane lowers.
data AddrPrimop
  = AddrIndexWord8
  | AddrReadWord8
  | AddrWriteWord8
  | AddrPlus
  | AddrMinus
  | AddrEq
  | AddrNe
  | AddrIndexInt8
  | AddrReadInt8
  | AddrWriteInt8
  deriving (Eq, Ord, Enum, Bounded, Show)

addrTable :: [(String, AddrPrimop)]
addrTable =
  [ ("indexWord8OffAddr#", AddrIndexWord8)
  , ("readWord8OffAddr#", AddrReadWord8)
  , ("writeWord8OffAddr#", AddrWriteWord8)
  , ("plusAddr#", AddrPlus)
  , ("minusAddr#", AddrMinus)
  , ("eqAddr#", AddrEq)
  , ("neAddr#", AddrNe)
  , ("indexInt8OffAddr#", AddrIndexInt8)
  , ("readInt8OffAddr#", AddrReadInt8)
  , ("writeInt8OffAddr#", AddrWriteInt8)
  ]

-- | Classify an @Addr#@ primop spelling; 'Nothing' for any other.
addrPrimopByName :: String -> Maybe AddrPrimop
addrPrimopByName = (`lookup` addrTable)

-- | Validate raw CString bytes: every byte in @[0,255]@ and no
-- interior NUL (the terminating NUL is the @+1@ in the global type,
-- never part of the payload).
validateCStringBytes :: [Int] -> Either String ()
validateCStringBytes bs
  | any (\b -> b < 0 || b > 255) bs =
      Left "MstgToLlvm: CString byte out of range"
  | any (== 0) bs =
      Left "MstgToLlvm: CString literal with interior NUL byte"
  | otherwise = Right ()

-- | The value type of a CString global holding @n@ payload bytes.
cstringGlobalType :: Int -> LlvmType
cstringGlobalType n = TyArray (fromIntegral (n + 1)) (TyInt 8)

-- Note [W275 Static Rodata and UTF-8 Validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A CString\/UTF-8 literal is static rodata, not an ordinary global:
-- @private unnamed_addr constant [n+1 x i8] c"..."@ at alignment 1
-- with no explicit section (the target linker places it in its
-- rodata\/cstring section -- ELF @.rodata.str1.1@, Mach-O
-- @__TEXT,__cstring@ -- whose spelling is target-specific), so
-- identical literals may merge and no host timestamp, map iteration
-- or caller list order can leak into the bytes. 'validateUtf8Bytes'
-- is strict RFC 3629 decoding (overlong forms, UTF-16 surrogates,
-- code points above U+10FFFF, truncated sequences and stray
-- continuation bytes all refuse) on top of the CString byte-range
-- and interior-NUL rules. 'lowerRodataGlobals' sorts by name and
-- deduplicates identical @(name, bytes)@ pairs, refusing one name
-- bound to two different byte strings.

-- | Validate raw bytes as strict UTF-8 (See Note [W275 Static Rodata
-- and UTF-8 Validation]): byte range, no interior NUL, and a total
-- decoder rejecting overlong, surrogate and out-of-range forms.
validateUtf8Bytes :: [Int] -> Either String ()
validateUtf8Bytes bs
  | any (\b -> b < 0 || b > 255) bs =
      Left "MstgToLlvm: UTF-8 byte out of range"
  | any (== 0) bs =
      Left "MstgToLlvm: UTF-8 literal with interior NUL byte"
  | validUtf8 bs = Right ()
  | otherwise = Left "MstgToLlvm: invalid UTF-8 byte sequence"
  where
    cont :: Int -> Bool
    cont b = b >= 128 && b <= 191
    validUtf8 [] = True
    validUtf8 (224 : c : d : r) = c >= 160 && c <= 191 && cont d && validUtf8 r
    validUtf8 (237 : c : d : r) = c >= 128 && c <= 159 && cont d && validUtf8 r
    validUtf8 (240 : c : d : e : r) =
      c >= 144 && c <= 191 && cont d && cont e && validUtf8 r
    validUtf8 (244 : c : d : e : r) =
      c >= 128 && c <= 143 && cont d && cont e && validUtf8 r
    validUtf8 (b : c : d : r)
      | b >= 225 && b <= 239 && b /= 237 && cont c && cont d = validUtf8 r
    validUtf8 (b : c : r)
      | b >= 194 && b <= 223 && cont c = validUtf8 r
    validUtf8 (b : r) = if b < 128 then validUtf8 r else False

-- | The shared static-rodata global shape (See Note [W275 Static
-- Rodata and UTF-8 Validation]).
mkRodataGlobal :: String -> [Int] -> LlvmGlobal
mkRodataGlobal name bs = LlvmGlobal
  { globName = name
  , globLinkage = LPrivate
  , globVisibility = VDefault
  , globIsConst = True
  , globType = cstringGlobalType (length bs)
  , globInit = Just (ConstCString (BS.pack (map fromIntegral bs)))
  , globSection = Nothing
  , globAlign = Just 1
  , globUnnamedAddr = UAGlobal
  , globAttrs = []
  }

-- | Lower one CString literal to its static rodata global,
-- failing closed on an empty name, an interior NUL, or an
-- out-of-range byte.
lowerCStringGlobal :: String -> [Int] -> Either String LlvmGlobal
lowerCStringGlobal name bs
  | null name = Left "MstgToLlvm: CString global with an empty name"
  | otherwise = case validateCStringBytes bs of
      Left e -> Left e
      Right () -> Right (mkRodataGlobal name bs)

-- | Lower one UTF-8 literal to its static rodata global, failing
-- closed on an empty name or any non-UTF-8 byte sequence.
lowerUtf8Global :: String -> [Int] -> Either String LlvmGlobal
lowerUtf8Global name bs
  | null name = Left "MstgToLlvm: UTF-8 global with an empty name"
  | otherwise = case validateUtf8Bytes bs of
      Left e -> Left e
      Right () -> Right (mkRodataGlobal name bs)

-- | Lower a batch of CString literals to rodata globals in canonical
-- name order (See Note [W275 Static Rodata and UTF-8 Validation]):
-- identical @(name, bytes)@ pairs deduplicate, one name bound to two
-- different byte strings refuses.
lowerRodataGlobals :: [(String, [Int])] -> Either String [LlvmGlobal]
lowerRodataGlobals specs = case dedup (sortBy (comparing fst) specs) of
  Left e -> Left e
  Right canonical -> mapM (uncurry lowerCStringGlobal) canonical
  where
    dedup [] = Right []
    dedup ((n, b) : rest) = case rest of
      ((n2, b2) : rest2)
        | n == n2 && b == b2 -> dedup ((n, b) : rest2)
        | n == n2 ->
            Left ("MstgToLlvm: conflicting rodata bytes for global " ++ n)
      _ -> fmap ((n, b) :) (dedup rest)

-- | Canonical name order for rodata globals, so emission order never
-- depends on caller list or map iteration order.
sortRodataGlobals :: [LlvmGlobal] -> [LlvmGlobal]
sortRodataGlobals = sortBy (comparing globName)

-- | Lower a pointer to a CString global's first byte: an inbounds
-- @getelementptr@ with indices @(0, 0)@ over the array type.
lowerCStringPtr :: String -> Int -> LlvmInst
lowerCStringPtr name len =
  IGetElementPtr True (cstringGlobalType len) (ValGlobal name)
    [ValConst (ConstInt (TyInt 32) 0), ValConst (ConstInt (TyInt 32) 0)]

-- | Whether an application supplies a function's full arity or a
-- proper partial application (a PAP closure).
data PapShape = PapFull | PapPartial
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Classify an application of @supplied@ arguments to a function of
-- @total@ arity. Fails closed on a non-function arity, a negative
-- supply, or over-application (more actuals than formals): a PAP is
-- exactly @0 < supplied < total@ at this layer, and the remaining
-- arity is 'remainingArity'.
papShape :: Int -> Int -> Either String PapShape
papShape total supplied
  | total < 1 =
      Left ("MstgToLlvm: PAP of a non-function arity: " ++ show total)
  | supplied < 0 =
      Left ("MstgToLlvm: PAP with a negative supplied count: " ++ show supplied)
  | supplied > total =
      Left ("MstgToLlvm: over-applied PAP: " ++ show supplied
        ++ " actuals for arity " ++ show total)
  | supplied == total = Right PapFull
  | otherwise = Right PapPartial

-- | Arguments still owed after a partial application of @supplied@
-- arguments to a function of @total@ arity; 'Right' 0 exactly for a
-- full application. Same fail-closed refusals as 'papShape'.
remainingArity :: Int -> Int -> Either String Int
remainingArity total supplied = case papShape total supplied of
  Left e -> Left e
  Right PapFull -> Right 0
  Right PapPartial -> Right (total - supplied)

-- | Lower one indirect closure\/PAP call through a callee value
-- (a loaded code pointer or trampoline): a plain @fastcc@ call --
-- never @musttail@, since the callee prototype crosses a heap
-- dispatch -- failing closed on a non-function type, a variadic
-- prototype, or an arity disagreement with the pinned prototype.
lowerPapCall :: LlvmType -> LlvmValue -> [LlvmValue] -> Either String LlvmInst
lowerPapCall ft callee args = case ft of
  TyFun _ params vararg
    | vararg ->
        Left "MstgToLlvm: PAP call to a variadic function type"
    | length args /= length params ->
        Left ("MstgToLlvm: PAP call arity disagrees: prototype needs "
          ++ show (length params) ++ " args, got " ++ show (length args))
    | otherwise -> Right (ICall TailNone CCFast ft callee args [])
  _ -> Left "MstgToLlvm: PAP call with a non-function type"

-- | One @MutVar#@ primop shape (the lane under @IORef@).
data MutVarPrimop
  = MvNew
  | MvRead
  | MvWrite
  | MvSwap
  | MvCas
  | MvAtomicModify
  deriving (Eq, Ord, Enum, Bounded, Show)

mvTable :: [(String, MutVarPrimop)]
mvTable =
  [ ("newMutVar#", MvNew)
  , ("readMutVar#", MvRead)
  , ("writeMutVar#", MvWrite)
  , ("atomicSwapMutVar#", MvSwap)
  , ("casMutVar#", MvCas)
  , ("atomicModifyMutVar#", MvAtomicModify)
  ]

-- | Classify a @MutVar#@ primop spelling; 'Nothing' for any other.
mutVarPrimopByName :: String -> Maybe MutVarPrimop
mutVarPrimopByName = (`lookup` mvTable)

-- | Primop argument count including the trailing @State#@ token.
mutVarPrimopArity :: MutVarPrimop -> Int
mutVarPrimopArity MvNew = 2
mutVarPrimopArity MvRead = 2
mutVarPrimopArity MvWrite = 3
mutVarPrimopArity MvSwap = 3
mutVarPrimopArity MvCas = 4
mutVarPrimopArity MvAtomicModify = 3

-- | A cell payload type must be a value type: @label@, @metadata@
-- and function types cannot live in a @MutVar#@ cell.
validateCellType :: LlvmType -> Either String ()
validateCellType ty
  | validAbiType ty = Right ()
  | otherwise =
      Left ("MstgToLlvm: MutVar cell of non-value type: " ++ show ty)

-- | Lower @readMutVar#@ as a plain load of the pinned payload type
-- (the erased @State#@ token is sequencing only, never a value).
lowerMutVarRead :: LlvmType -> LlvmValue -> Either String LlvmInst
lowerMutVarRead ty cell = case validateCellType ty of
  Left e -> Left e
  Right () -> Right (ILoad ty cell Nothing False)

-- | Lower @writeMutVar#@ as a plain store of the pinned payload
-- type through the cell pointer.
lowerMutVarWrite :: LlvmType -> LlvmValue -> LlvmValue -> Either String LlvmInst
lowerMutVarWrite ty cell val = case validateCellType ty of
  Left e -> Left e
  Right () -> Right (IStore val cell Nothing False)

-- Note [W277 Atomic Primops seq_cst]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'casMutVar#' and the cell update inside 'atomicModifyMutVar#'
-- lower to one strong (never weak) @cmpxchg@ at @seq_cst@ success
-- and failure ordering, system scope, with the cell's natural
-- alignment ('atomicAlignBytes'): 'lowerAtomicModifyMutVarCas'
-- emits the single CAS attempt of the modify loop -- the caller
-- recomputes the pure function on the observed predecessor and
-- retries, exactly the loop the RTS performs -- so no read-then-
-- write pair ever crosses the cell. 'atomicReadIntArray#' is a
-- @seq_cst@ @atomicrmw add 0@ (a pure atomic load returning the
-- predecessor, mirroring the bitcode lane) and
-- 'atomicWriteIntArray#' is one @seq_cst@ atomic store, both at
-- 8-byte word alignment over the byte-array payload slot.
-- Non-atomic-capable cell types (aggregates, floats, function,
-- label or metadata types, and integer widths LLVM cannot order)
-- refuse fail-closed instead of emitting an unordered access.

-- | Natural alignment in bytes of an atomic cell of this type:
-- word pointers and 64-bit words are 8, narrower integers scale
-- down; anything else refuses.
atomicAlignBytes :: LlvmType -> Either String Int
atomicAlignBytes TyPtr = Right 8
atomicAlignBytes (TyInt 64) = Right 8
atomicAlignBytes (TyInt 32) = Right 4
atomicAlignBytes (TyInt 16) = Right 2
atomicAlignBytes (TyInt 8) = Right 1
atomicAlignBytes ty =
  Left ("MstgToLlvm: no atomic alignment for cell type: " ++ show ty)

-- | Lower @casMutVar#@: one strong @seq_cst@ @cmpxchg@ on the cell.
lowerCasMutVar :: LlvmType -> LlvmValue -> LlvmValue -> LlvmValue
  -> Either String LlvmInst
lowerCasMutVar ty cell old new = case atomicAlignBytes ty of
  Left e -> Left e
  Right al -> Right (ICmpXchg False cell old new AOSeqCst AOSeqCst
    SyncSystem (Just al))

-- | Lower one CAS attempt of @atomicModifyMutVar#@: the caller
-- passes the observed predecessor as @expected@ and the pure
-- function's replacement as @new@, and retries on failure (the
-- @cmpxchg@ predecessor tells it the attempt lost).
lowerAtomicModifyMutVarCas :: LlvmType -> LlvmValue -> LlvmValue
  -> LlvmValue -> Either String LlvmInst
lowerAtomicModifyMutVarCas ty cell expected new =
  lowerCasMutVar ty cell expected new

-- | Lower @atomicReadIntArray#@: @seq_cst@ @atomicrmw add 0@ on
-- the payload slot, returning the predecessor word.
lowerAtomicReadIntArray :: LlvmValue -> Either String LlvmInst
lowerAtomicReadIntArray slot =
  Right (IAtomicRMW RMWAdd slot (ValConst (ConstInt (TyInt 64) 0))
    AOSeqCst SyncSystem False (Just 8))

-- | Lower @atomicWriteIntArray#@: one @seq_cst@ atomic store on
-- the payload slot.
lowerAtomicWriteIntArray :: LlvmValue -> LlvmValue -> Either String LlvmInst
lowerAtomicWriteIntArray slot val =
  Right (IStoreAtomic val slot 8 AOSeqCst SyncSystem)

-- Note [W276 MVar Wait and Wake Hooks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgToLlvmBitcode' lowers @MVar#@ cells inline over a 24-byte
-- lock/flag/value cell (see Note [MVar Cells] there): blocking
-- @takeMVar#@\/@readMVar#@ spin on the full flag releasing the cell
-- lock and yielding, and @putMVar#@ blocks on a full cell before
-- filling it (waking takers). This section pins that wait\/wake
-- policy in one auditable place, like the @MutVar#@ table above:
-- 'mVarPrimopByName' classifies only the eight GHC spellings,
-- 'validateMVarPrimop' fails closed on any other name or arity,
-- 'mVarHook' names the RTS hook kind a primop needs ('MVarWaitHook'
-- for the blocking consumers, 'MVarWakeHook' for the producers
-- that wake them, 'MVarNoHook' for allocation\/comparison), and
-- 'lowerMVarHook' emits the pinned @CCC@ hook call. Payloads wider
-- than the single 8-byte slot refuse at 'validateMVarPayload',
-- mirroring the emitter's width check instead of truncating.

-- | One @MVar#@ primop shape.
data MVarPrimop
  = MvrNew
  | MvrNewEmpty
  | MvrTake
  | MvrPut
  | MvrRead
  | MvrTryTake
  | MvrTryPut
  | MvrSame
  deriving (Eq, Ord, Enum, Bounded, Show)

mvarTable :: [(String, MVarPrimop)]
mvarTable =
  [ ("newMVar#", MvrNew)
  , ("newEmptyMVar#", MvrNewEmpty)
  , ("takeMVar#", MvrTake)
  , ("putMVar#", MvrPut)
  , ("readMVar#", MvrRead)
  , ("tryTakeMVar#", MvrTryTake)
  , ("tryPutMVar#", MvrTryPut)
  , ("sameMVar#", MvrSame)
  ]

-- | Classify an @MVar#@ primop spelling; 'Nothing' for any other.
mVarPrimopByName :: String -> Maybe MVarPrimop
mVarPrimopByName = (`lookup` mvarTable)

-- | Primop argument count including any trailing @State#@ token
-- (@sameMVar#@ takes no state token).
mVarPrimopArity :: MVarPrimop -> Int
mVarPrimopArity MvrNew = 1
mVarPrimopArity MvrNewEmpty = 1
mVarPrimopArity MvrTake = 2
mVarPrimopArity MvrPut = 3
mVarPrimopArity MvrRead = 2
mVarPrimopArity MvrTryTake = 2
mVarPrimopArity MvrTryPut = 3
mVarPrimopArity MvrSame = 2

-- | Fail-closed arity check for an @MVar#@ primop spelling: unknown
-- names and any arity but the pinned one refuse.
validateMVarPrimop :: String -> Int -> Either String ()
validateMVarPrimop name nargs = case mVarPrimopByName name of
  Nothing -> Left ("MstgToLlvm: unknown MVar primop: " ++ name)
  Just primop
    | nargs == mVarPrimopArity primop -> Right ()
    | otherwise -> Left ("MstgToLlvm: " ++ name ++ " needs "
        ++ show (mVarPrimopArity primop) ++ " arg, got " ++ show nargs)

-- | An @MVar#@ payload must fit the single 8-byte value slot: a
-- scalar integer of at most 64 bits, a pointer, or a float\/double.
-- Aggregate, function, label and metadata payloads refuse.
validateMVarPayload :: LlvmType -> Either String ()
validateMVarPayload ty = case ty of
  TyInt w
    | w > 0 && w <= 64 -> Right ()
  TyPtr -> Right ()
  TyFloat -> Right ()
  TyDouble -> Right ()
  _ -> Left ("MstgToLlvm: MVar payload wider than one word: " ++ show ty)

-- | The RTS hook kind an @MVar#@ primop needs (see Note [W276 MVar
-- Wait and Wake Hooks]).
data MVarHook = MVarWaitHook | MVarWakeHook | MVarNoHook
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Blocking consumers wait for a producer; producers (@putMVar#@,
-- and @tryPutMVar#@ when it succeeds) wake a waiting consumer;
-- allocation, the non-blocking @tryTakeMVar#@ attempt and the
-- pointer comparison need no hook call.
mVarHook :: MVarPrimop -> MVarHook
mVarHook MvrTake = MVarWaitHook
mVarHook MvrRead = MVarWaitHook
mVarHook MvrPut = MVarWakeHook
mVarHook MvrTryPut = MVarWakeHook
mVarHook _ = MVarNoHook

-- | RTS hook label for a primop: the wait\/wake labels are the
-- shared hooks; the remaining primops name their own (hookless)
-- lane so traces stay readable.
mVarHookLabel :: MVarPrimop -> String
mVarHookLabel primop = case mVarHook primop of
  MVarWaitHook -> "mstg.mvar.wait"
  MVarWakeHook -> "mstg.mvar.wake"
  MVarNoHook -> case primop of
    MvrNew -> "mstg.mvar.new"
    MvrNewEmpty -> "mstg.mvar.newEmpty"
    MvrTryTake -> "mstg.mvar.tryTake"
    MvrSame -> "mstg.mvar.same"
    _ -> "mstg.mvar.none"

-- | Whether the primop can block: @takeMVar#@\/@readMVar#@ on an
-- empty cell and @putMVar#@ on a full cell block; every other
-- @MVar#@ primop is a single non-blocking attempt.
mVarIsBlocking :: MVarPrimop -> Bool
mVarIsBlocking MvrTake = True
mVarIsBlocking MvrRead = True
mVarIsBlocking MvrPut = True
mVarIsBlocking _ = False

-- | Lower the wait\/wake RTS hook for one primop as a plain @CCC@
-- call @void @label(ptr %cell)@. Primops with no hook, and unknown
-- spellings, refuse instead of emitting a spurious call.
lowerMVarHook :: String -> LlvmValue -> Either String LlvmInst
lowerMVarHook name cell = case mVarPrimopByName name of
  Just primop -> case mVarHook primop of
    MVarNoHook -> Left ("MstgToLlvm: " ++ name ++ " has no MVar hook")
    _ -> Right (ICall TailNone CCC
      (TyFun TyVoid [TyPtr] False)
      (ValGlobal (mVarHookLabel primop)) [cell] [])
  Nothing -> Left ("MstgToLlvm: unknown MVar primop: " ++ name)

-- Note [W275 Boxed Array and Explicit Handler Frames]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The boxed @Array#@\\/@MutableArray#@ lane (See Note [ByteArray
-- Buffers] in 'MstgToLlvmBitcode' for the byte twin): 'newArray#'
-- allocates a zeroed word buffer whose word 0 holds the exact
-- element count (so 'sizeofArray#'\\/'getSizeofMutableArray#'
-- report exactly) and whose words @1..n@ hold lifted element
-- pointers, filled with the initial element by a bounded loop in
-- the emitter. Elements are always 'TyPtr': an unboxed element
-- type refuses at 'validateArrayElemType' instead of laundering
-- through integers. 'unsafeFreezeArray#' is identity (same
-- pointer, like the 'ByteArray#' lane). 'arrayPrimopByName' is
-- total: unknown spellings are 'Nothing', never a silent default.
--
-- 'catch#'\\/'raise#' run on an explicit handler-frame stack, not
-- only a depth counter: each 'catch#' pushes a 'HandlerFrame'
-- (previous-frame pointer, handler closure pointer; see
-- 'handlerFrameType') onto the @mstg.exnFrameHead@ linked list
-- before calling its action and pops it as the action returns,
-- so the nearest enclosing handler is the list head at every
-- raise. 'auditHandlerStack' is the pure mirror: pops and raises
-- against an empty stack refuse. The status-return unwind of
-- See Note [Status-Return Exception Lowering] in
-- 'MstgToLlvmBitcode' carries the dead result back to that
-- nearest frame; the frame stack makes the nesting explicit and
-- auditable in the emitted IR.

-- | One boxed @Array#@ primop shape.
data ArrayPrimop
  = ArNew
  | ArRead
  | ArWrite
  | ArIndex
  | ArSizeOf
  | ArSizeOfMutable
  | ArGetSizeOfMutable
  | ArFreeze
  | ArAtomicReadInt
  | ArAtomicWriteInt
  deriving (Eq, Ord, Enum, Bounded, Show)

arTable :: [(String, ArrayPrimop)]
arTable =
  [ ("newArray#", ArNew)
  , ("readArray#", ArRead)
  , ("writeArray#", ArWrite)
  , ("indexArray#", ArIndex)
  , ("sizeofArray#", ArSizeOf)
  , ("sizeofMutableArray#", ArSizeOfMutable)
  , ("getSizeofMutableArray#", ArGetSizeOfMutable)
  , ("unsafeFreezeArray#", ArFreeze)
  , ("atomicReadIntArray#", ArAtomicReadInt)
  , ("atomicWriteIntArray#", ArAtomicWriteInt)
  ]

-- | Classify a boxed @Array#@ primop spelling; 'Nothing' otherwise.
arrayPrimopByName :: String -> Maybe ArrayPrimop
arrayPrimopByName = (`lookup` arTable)

-- | Primop argument count including any trailing @State#@ token.
arrayPrimopArity :: ArrayPrimop -> Int
arrayPrimopArity ArNew = 3
arrayPrimopArity ArRead = 3
arrayPrimopArity ArWrite = 4
arrayPrimopArity ArIndex = 2
arrayPrimopArity ArSizeOf = 1
arrayPrimopArity ArSizeOfMutable = 1
arrayPrimopArity ArGetSizeOfMutable = 2
arrayPrimopArity ArFreeze = 2
arrayPrimopArity ArAtomicReadInt = 3
arrayPrimopArity ArAtomicWriteInt = 4

-- | Whether the primop mutates a @MutableArray#@ (or creates one).
isMutableArrayPrimop :: ArrayPrimop -> Bool
isMutableArrayPrimop ArNew = True
isMutableArrayPrimop ArRead = True
isMutableArrayPrimop ArWrite = True
isMutableArrayPrimop ArIndex = False
isMutableArrayPrimop ArSizeOf = False
isMutableArrayPrimop ArSizeOfMutable = False
isMutableArrayPrimop ArGetSizeOfMutable = False
isMutableArrayPrimop ArFreeze = True
isMutableArrayPrimop ArAtomicReadInt = True
isMutableArrayPrimop ArAtomicWriteInt = True

-- | A statically known @newArray#@ element count must be
-- non-negative, exactly like 'validateByteArraySize'.
validateArrayLength :: Integer -> Either String ()
validateArrayLength n
  | n >= 0 = Right ()
  | otherwise = Left ("MstgToLlvm: newArray# negative length: " ++ show n)

-- | Boxed array elements are lifted pointers only.
validateArrayElemType :: LlvmType -> Either String ()
validateArrayElemType TyPtr = Right ()
validateArrayElemType ty =
  Left ("MstgToLlvm: Array element of non-pointer type: " ++ show ty)

-- | Lower one boxed element load through its word slot pointer.
lowerArrayLoad :: LlvmValue -> Either String LlvmInst
lowerArrayLoad slot = Right (ILoad TyPtr slot Nothing False)

-- | Lower one boxed element store through its word slot pointer.
lowerArrayStore :: LlvmValue -> LlvmValue -> Either String LlvmInst
lowerArrayStore slot val = Right (IStore val slot Nothing False)

-- | One explicit-stack handler frame: the handler name for the
-- pure audit, plus the dynamic nesting depth at push time.
data HandlerFrame = HandlerFrame
  { hfHandler :: String
  , hfDepth :: Int
  } deriving (Eq, Show)

-- | The emitted frame layout: @{ ptr prev, ptr handler }@, linked
-- through the @mstg.exnFrameHead@ global in the bitcode lane.
handlerFrameType :: LlvmType
handlerFrameType = TyStruct False [TyPtr, TyPtr]

-- | One event in a handler-frame trace.
data ExnEvent = ExPush String | ExPop | ExRaise
  deriving (Eq, Show)

-- | Push a frame: the new frame becomes the nearest handler.
exnPush :: String -> [HandlerFrame] -> [HandlerFrame]
exnPush h fs = HandlerFrame h (length fs + 1) : fs

-- | Pop the nearest frame; 'Nothing' on an empty stack.
exnPop :: [HandlerFrame] -> Maybe [HandlerFrame]
exnPop [] = Nothing
exnPop (_ : fs) = Just fs

-- | The nearest enclosing handler, if any.
exnNearest :: [HandlerFrame] -> Maybe String
exnNearest (f : _) = Just (hfHandler f)
exnNearest [] = Nothing

-- | Audit a handler-frame trace: a pop or a raise against an
-- empty stack refuses (an uncaught raise is a trap, and an
-- unmatched pop is a frame-discipline bug); 'Nothing' when clean.
auditHandlerStack :: [ExnEvent] -> Maybe String
auditHandlerStack = go []
  where
    go fs (ExPush h : evs) = go (exnPush h fs) evs
    go fs (ExPop : evs) = case exnPop fs of
      Just fs' -> go fs' evs
      Nothing -> Just "MstgToLlvm: handler frame pop on empty stack"
    go [] (ExRaise : _) =
      Just "MstgToLlvm: raise with no enclosing handler frame"
    go fs (ExRaise : evs) = go fs evs
    go _ [] = Nothing

-- | Fail-closed audit over a whole module (See Note [W269
-- CString\/Addr, PAP and IORef Parity]): CString globals carry no
-- interior NUL, agree in length and type, and are constant;
-- @<code>.apply@ trampolines agree in return type with their base
-- code function when present, and calls to a trampoline agree with
-- the trampoline declaration exactly; no load or store moves a
-- non-value type. 'Nothing' when clean.
auditCStringPapIORef :: LlvmModule -> Maybe String
auditCStringPapIORef m =
  firstJustMay [ auditCStringGlobal g | g <- modGlobals m ]
  `orElse` firstJustMay [ auditTramp f | f <- modFuncs m ]
  `orElse` firstJustMay
    [ auditInst f inst
    | f <- modFuncs m
    , blk <- maybe [] id (funBody f)
    , inst <- blockInsts blk
    ]
  where
    orElse (Just e) _ = Just e
    orElse Nothing other = other
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditCStringGlobal g = case globInit g of
      Just (ConstCString bs)
        | BS.any (== 0) bs ->
            Just ("MstgToLlvm: CString global " ++ globName g
              ++ " has an interior NUL byte")
        | globType g /= cstringGlobalType (BS.length bs) ->
            Just ("MstgToLlvm: CString global " ++ globName g
              ++ " type disagrees with its byte length: " ++ show (globType g))
        | not (globIsConst g) ->
            Just ("MstgToLlvm: CString global " ++ globName g
              ++ " is not constant")
        | otherwise -> Nothing
      _ -> Nothing
    applySuffix = ".apply"
    baseName name
      | applySuffix `isSuffixOf` name =
          Just (take (length name - length applySuffix) name)
      | otherwise = Nothing
    lookupFunc name =
      case [ f | f <- modFuncs m, funName f == name ] of
        (f : _) -> Just f
        [] -> Nothing
    auditTramp f = case baseName (funName f) of
      Nothing -> Nothing
      Just base -> case lookupFunc base of
        Nothing -> Nothing
        Just bf
          | funRetType f /= funRetType bf ->
              Just ("MstgToLlvm: apply trampoline " ++ funName f
                ++ " return type disagrees with base function " ++ base)
          | otherwise -> Nothing
    auditInst f inst = case inst of
      ICall _ _ ft (ValGlobal callee) args _
        | Just _ <- baseName callee -> auditTrampCall f callee ft args
        | otherwise -> Nothing
      ICall _ _ _ _ _ _ -> Nothing
      ILoad ty _ _ _ ->
        if validAbiType ty
          then Nothing
          else Just ("MstgToLlvm: load of non-value type: " ++ show ty)
      IStore val _ _ _ ->
        if storedValueOk val
          then Nothing
          else Just ("MstgToLlvm: store of non-value type: " ++ show val)
      _ -> Nothing
    auditTrampCall f callee ft args = case lookupFunc callee of
      Nothing -> Nothing
      Just tf -> case ft of
        TyFun ret params vararg
          | vararg || ret /= funRetType tf
            || params /= map fst (funParams tf)
            || length args /= length params ->
              Just ("MstgToLlvm: call to apply trampoline " ++ callee
                ++ " in " ++ funName f ++ " disagrees with its declaration")
          | otherwise -> Nothing
        _ -> Just ("MstgToLlvm: call to apply trampoline " ++ callee
          ++ " in " ++ funName f ++ " has a non-function type")
    storedValueOk val = case val of
      ValConstTy ty _ -> validAbiType ty
      ValConst (ConstInt ty _) -> validAbiType ty
      ValConst (ConstBitCast ty _) -> validAbiType ty
      _ -> True

-- | Pipe-member policy for the resumable @ghc | ghc@ LLVM stage
-- (@--dump-mstg | --from-mstg@): a multi-module link unit names each
-- member once, names an entry member that is present, and reads
-- stdin (@\"-\"@) for at most one member -- stdin is a single stream
-- and a second \"-\" would silently re-read EOF as an empty module.
-- Fail-closed refusals carry the offending name or count.
validatePipeMembers :: String -> [(String, String)] -> Either String ()
validatePipeMembers entry members
  | entry `notElem` map fst members =
      Left ("MstgToLlvm: entry module " ++ entry ++ " is not a pipe member")
  | dup /= [] =
      Left ("MstgToLlvm: duplicate pipe member: " ++ unwords dup)
  | stdinCount > 1 =
      Left ("MstgToLlvm: " ++ show stdinCount
        ++ " pipe members read stdin; at most one may")
  | otherwise = Right ()
  where
    names = map fst members
    dup = [n | n <- names, length (filter (== n) names) > 1]
    stdinCount = length [() | (_, "-") <- members]

-- | Stream refusal gate applied before any MSTG thaw on the pipe
-- path: an empty stream is never a module (an upstream stage that
-- died must fail closed here, not lower an empty link unit), and a
-- stream carrying the binary @BMSTG@ magic must carry the whole
-- 7-byte header. Text streams are left to the thaw for full
-- structural refusal.
checkPipeStreamBytes :: BS.ByteString -> Either String ()
checkPipeStreamBytes bs
  | BS.null bs = Left "MstgToLlvm: empty MSTG stream refused"
  | BS.pack (BS.unpack (BS.take 3 bs)) == BS.pack (mapEnum "BMS")
    && BS.length bs < 7 =
      Left "MstgToLlvm: truncated BMSTG header refused"
  | otherwise = Right ()
  where
    mapEnum = map (toEnum . fromEnum)

-- Note [W271 Float Conversions, Heap Closures and Fastcc/Tailcc]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgToLlvmBitcode' already lowers @Double#@\/@Float#@ primops to
-- real @fadd@\/@fmul@\/@fptosi@\/@sitofp@ (never integer stand-ins),
-- materializes first-class functions as heap closure objects
-- (@[funTag | code | caps...]@ fat slots, floats riding the word
-- lane by exact bitcast, see 'materializeClosure' there), and emits
-- top-level\/worker functions under @fastcc@ with @musttail@ used
-- only where the prototype and convention agree. This section pins
-- the fail-closed policy layer for those three lanes in one
-- auditable home (mirroring Note [W268 Float/Wide/Tail Parity]):
-- 'floatConvByName'\/'lowerFloatConv' classify the GHC conversion
-- spellings with pinned source\/destination lanes and refuse any
-- lane\/operator mismatch instead of emitting an unverifiable
-- cast; 'HeapClosureSpec'\/'lowerHeapClosureAlloc' plus
-- 'lowerHeapClosureSeq' validate and emit the heap-closure
-- allocation store sequence (tag @-3@, code pointer, captures)
-- mirroring @allocObject@; and 'lowerTailccSeq' emits a guaranteed
-- @tailcc@ tail jump only from a @tailcc@ caller with an exact
-- prototype -- LLVM 21 @opt -passes=verify@ rejects a @musttail@
-- @tailcc@ call from a @fastcc@ caller (@cannot guarantee tail call
-- due to mismatched calling conv@, probed against 21.1.8), so the
-- downgrade-to-hint path stays with 'classifyTail'.
-- 'auditFloatHeapClosureCc' -- run by 'lowerDocWithLayoutTarget' in
-- 'MstgToLlvmBitcode' over the canonicalized module -- refuses a
-- @sitofp@\/@uitofp@ whose destination is not a float lane, a
-- @fptosi@\/@fptoui@ whose destination is not an integer lane, a
-- constant float bitcast to the wrong integer width, a @musttail@
-- @tailcc@ call from a non-@tailcc@ caller, and a heap store of a
-- non-value type: the corrupt shapes that would otherwise encode
-- cleanly and only fail at the external verifier.

-- | One float conversion shape: cast operator with pinned
-- @(source, destination)@ lanes.
data FloatConv = FloatConv
  { fcOp   :: !CastOp
  , fcSrc  :: !LlvmType
  , fcDest :: !LlvmType
  } deriving (Eq, Show)

floatConvTable :: [(String, FloatConv)]
floatConvTable =
  [ ("int2Float#", FloatConv CSIToFP (TyInt 64) TyFloat)
  , ("word2Float#", FloatConv CUIToFP (TyInt 64) TyFloat)
  , ("float2Int#", FloatConv CFPToSI TyFloat (TyInt 64))
  , ("intToFloat#", FloatConv CSIToFP (TyInt 64) TyFloat)
  , ("wordToFloat#", FloatConv CUIToFP (TyInt 64) TyFloat)
  , ("floatToInt#", FloatConv CFPToSI TyFloat (TyInt 64))
  , ("floatToWord#", FloatConv CFPToUI TyFloat (TyInt 64))
  , ("floatToDouble#", FloatConv CFPExt TyFloat TyDouble)
  , ("float2Double#", FloatConv CFPExt TyFloat TyDouble)
  , ("int2Double#", FloatConv CSIToFP (TyInt 64) TyDouble)
  , ("word2Double#", FloatConv CUIToFP (TyInt 64) TyDouble)
  , ("double2Int#", FloatConv CFPToSI TyDouble (TyInt 64))
  , ("double2Float#", FloatConv CFPTrunc TyDouble TyFloat)
  , ("intToDouble#", FloatConv CSIToFP (TyInt 64) TyDouble)
  , ("wordToDouble#", FloatConv CUIToFP (TyInt 64) TyDouble)
  , ("doubleToInt#", FloatConv CFPToSI TyDouble (TyInt 64))
  , ("doubleToWord#", FloatConv CFPToUI TyDouble (TyInt 64))
  , ("doubleToFloat#", FloatConv CFPTrunc TyDouble TyFloat)
  , ("int64ToDouble#", FloatConv CSIToFP (TyInt 64) TyDouble)
  , ("doubleToInt64#", FloatConv CFPToSI TyDouble (TyInt 64))
  , ("castFloatToWord32#", FloatConv CBitCast TyFloat (TyInt 32))
  , ("castWord32ToFloat#", FloatConv CBitCast (TyInt 32) TyFloat)
  , ("castDoubleToWord64#", FloatConv CBitCast TyDouble (TyInt 64))
  , ("castWord64ToDouble#", FloatConv CBitCast (TyInt 64) TyDouble)
  ]

-- | Classify a float-conversion primop spelling with its pinned
-- lanes; 'Nothing' for any other primop.
floatConvByName :: String -> Maybe FloatConv
floatConvByName = (`lookup` floatConvTable)

isIntLane :: LlvmType -> Bool
isIntLane (TyInt _) = True
isIntLane (TyVector _ (TyInt _)) = True
isIntLane _ = False

-- | Whether a conversion's operator agrees with its pinned lanes:
-- numeric conversions land on their float\/integer lanes, @fpext@\/
-- @fptrunc@ cross between exactly @float@ and @double@, and bitcasts
-- pair @float@ with @i32@ and @double@ with @i64@ only.
floatConvLaneOk :: FloatConv -> Bool
floatConvLaneOk (FloatConv op src dest) = case op of
  CSIToFP -> isIntLane src && isFloatLaneType dest
  CUIToFP -> isIntLane src && isFloatLaneType dest
  CFPToSI -> isFloatLaneType src && isIntLane dest
  CFPToUI -> isFloatLaneType src && isIntLane dest
  CFPExt -> src == TyFloat && dest == TyDouble
  CFPTrunc -> src == TyDouble && dest == TyFloat
  CBitCast ->
    (src, dest) `elem`
      [ (TyFloat, TyInt 32), (TyDouble, TyInt 64)
      , (TyInt 32, TyFloat), (TyInt 64, TyDouble)
      ]
  _ -> False

-- | Lower one float conversion, failing closed when the operator
-- disagrees with the pinned lanes (wrong-lane casts are refused at
-- encode time, never emitted for the verifier to reject).
lowerFloatConv :: FloatConv -> LlvmValue -> Either String LlvmInst
lowerFloatConv conv val
  | floatConvLaneOk conv = Right (ICast (fcOp conv) val (fcDest conv))
  | otherwise =
      Left ("MstgToLlvm: float conversion lane mismatch: "
        ++ show (fcOp conv) ++ " " ++ show (fcSrc conv)
        ++ " -> " ++ show (fcDest conv))

-- | Heap-closure object tag (See Note [First-Class Function
-- Values] in 'MstgToLlvmBitcode'): disjoint from thunk (@0@),
-- indirection (@-1@) and black-hole (@-4@) tags.
closureFunTag :: Integer
closureFunTag = -3

-- | Fat-slot object type for @n@ payloads:
-- @{ i64 tag, (i64 word, ptr link) x n }@.
closureObjType :: Int -> LlvmType
closureObjType n =
  TyStruct False (TyInt 64 : concatMap (\_ -> [TyInt 64, TyPtr]) [1 .. n])

-- | Byte size of a heap closure with the given capture count:
-- the tag word plus one fat slot for the code pointer and one per
-- capture.
closureAllocSize :: Int -> Integer
closureAllocSize caps = 8 * (1 + 2 * (1 + toInteger caps))

-- | One heap-closure allocation shape: the outlined code label
-- plus the static capture types in payload order (payload 0 is the
-- code pointer; captures follow).
data HeapClosureSpec = HeapClosureSpec
  { hcCode     :: !String
  , hcCaptures :: ![LlvmType]
  } deriving (Eq, Show)

-- | Validate a heap-closure spec: a non-empty code label and only
-- value-type captures (@Double#@\/@Float#@ captures ride the word
-- lane by bitcast, pointers the pointer lane; function\/label\/
-- metadata types can never live in a payload slot).
validateHeapClosure :: HeapClosureSpec -> Either String ()
validateHeapClosure spec
  | null (hcCode spec) =
      Left "MstgToLlvm: heap closure with an empty code label"
  | otherwise = case filter (not . validAbiType) (hcCaptures spec) of
      (bad : _) ->
        Left ("MstgToLlvm: heap closure non-value capture type: " ++ show bad)
      [] -> Right ()

-- | Lower the heap-closure allocation itself: one @noalias@
-- @mstg.alloc@ call for exactly 'closureAllocSize' bytes, failing
-- closed on an invalid spec.
lowerHeapClosureAlloc :: HeapClosureSpec -> Either String LlvmInst
lowerHeapClosureAlloc spec = case validateHeapClosure spec of
  Left e -> Left e
  Right () ->
    Right (ICall TailNone CCFast
      (TyFun TyPtr [TyInt 64] False) (ValGlobal "mstg.alloc")
      [ValConst (ConstInt (TyInt 64)
        (closureAllocSize (length (hcCaptures spec))))]
      [ANoAlias])

captureLaneOk :: LlvmType -> Bool
captureLaneOk ty = case ty of
  TyPtr -> True
  TyFloat -> True
  TyDouble -> True
  TyInt w -> w >= 1 && w <= 64
  _ -> False

-- | Lower the heap-closure store sequence into a freshly allocated
-- object (See Note [W271 Float Conversions, Heap Closures and
-- Fastcc/Tailcc]): tag store, code-pointer slot, then one fat slot
-- per capture (float\/double captures bitcast to the word lane,
-- pointers stored to the pointer lane, idle lanes zeroed -- the
-- exact mirror of @allocObject@ in 'MstgToLlvmBitcode').
-- 'firstTmp' is the first free temporary index; fails closed on an
-- invalid spec, a capture count\/type disagreement with the spec,
-- or an unsupported capture lane.
lowerHeapClosureSeq
  :: HeapClosureSpec -> LlvmValue -> [(LlvmValue, LlvmType)] -> Int
  -> Either String [LlvmInst]
lowerHeapClosureSeq spec obj captures firstTmp = case validateHeapClosure spec of
  Left e -> Left e
  Right ()
    | length captures /= length (hcCaptures spec) ->
        Left ("MstgToLlvm: heap closure capture count disagrees: spec has "
          ++ show (length (hcCaptures spec)) ++ " captures, got "
          ++ show (length captures))
    | (bad : _) <- badLanes ->
        Left ("MstgToLlvm: heap closure capture lane unsupported: "
          ++ show bad)
    | otherwise -> Right insts
  where
    badLanes = [ t | (_, t) <- captures, not (captureLaneOk t) ]
    sty = closureObjType (1 + length captures)
    gep :: Int -> LlvmInst
    gep field =
      IGetElementPtr False sty obj
        [ValConst (ConstInt (TyInt 32) 0), ValConst (ConstInt (TyInt 32) (toInteger field))]
    wordField :: Int -> Int
    wordField p = 1 + 2 * p
    ptrField :: Int -> Int
    ptrField p = 2 + 2 * p
    storeAt :: Int -> Int -> LlvmValue -> [LlvmInst]
    storeAt tmp field val = [gep field, IStore val (ValTmp tmp) Nothing False]
    i64zero = ValConst (ConstInt (TyInt 64) 0)
    nullPtr = ValConstTy TyPtr ConstNull
    -- Tag slot (field 0) then code payload 0 (word zeroed, code in
    -- the pointer lane), matching 'allocObject'.
    header =
      storeAt firstTmp 0 (ValConst (ConstInt (TyInt 64) closureFunTag))
      ++ storeAt (firstTmp + 1) (wordField 0) i64zero
      ++ storeAt (firstTmp + 2) (ptrField 0)
           (ValConstTy TyPtr (ConstGlobalAddr (hcCode spec)))
    emitCapture :: Int -> Int -> (LlvmValue, LlvmType) -> (Int, [LlvmInst])
    emitCapture tmp p (val, ty) = case ty of
      TyPtr ->
        (tmp + 4, storeAt tmp (wordField p) i64zero
          ++ storeAt (tmp + 1) (ptrField p) val)
      TyDouble ->
        (tmp + 5, [ICast CBitCast val (TyInt 64)]
          ++ storeAt (tmp + 1) (wordField p) (ValTmp tmp)
          ++ storeAt (tmp + 2) (ptrField p) nullPtr)
      TyFloat ->
        (tmp + 6, [ICast CBitCast val (TyInt 32), ICast CZExt (ValTmp tmp) (TyInt 64)]
          ++ storeAt (tmp + 2) (wordField p) (ValTmp (tmp + 1))
          ++ storeAt (tmp + 3) (ptrField p) nullPtr)
      TyInt 64 ->
        (tmp + 4, storeAt tmp (wordField p) val
          ++ storeAt (tmp + 1) (ptrField p) nullPtr)
      TyInt w
        | w < 64 ->
            (tmp + 5, [ICast CZExt val (TyInt 64)]
              ++ storeAt (tmp + 1) (wordField p) (ValTmp tmp)
              ++ storeAt (tmp + 2) (ptrField p) nullPtr)
        | otherwise ->
            (tmp + 5, [ICast CTrunc val (TyInt 64)]
              ++ storeAt (tmp + 1) (wordField p) (ValTmp tmp)
              ++ storeAt (tmp + 2) (ptrField p) nullPtr)
      _ ->
        -- Unreachable: 'badLanes' refused every other lane above.
        (tmp, [])
    (_, captureInsts) = foldl step (firstTmp + 3, []) (zip [1 :: Int ..] captures)
      where
        step :: (Int, [LlvmInst]) -> (Int, (LlvmValue, LlvmType)) -> (Int, [LlvmInst])
        step (tmp, acc) (p, cap) =
          let (tmp', is) = emitCapture tmp p cap in (tmp', acc ++ is)
    insts = header ++ captureInsts

-- | Lower a guaranteed @tailcc@ tail jump: the @musttail@ call
-- immediately followed by the carrying @ret@. Fails closed unless
-- the site is in tail position, crosses no caller-stack spill, the
-- caller and callee conventions are both @tailcc@, the prototype
-- agrees exactly, and the call is non-variadic with the caller
-- return type (a @fastcc@ caller must never @musttail@ a @tailcc@
-- callee: LLVM 21 rejects it, see Note [W271 Float Conversions,
-- Heap Closures and Fastcc/Tailcc]).
lowerTailccSeq :: TailSite -> LlvmType -> LlvmValue -> [LlvmValue] -> Int -> Either String [LlvmInst]
lowerTailccSeq = lowerCcTailSeq "tailcc" CCTail

-- | Lower a guaranteed @fastcc@ tail jump: the @musttail@ call
-- immediately followed by the carrying @ret@. Fails closed unless
-- the site is in tail position, crosses no caller-stack spill, the
-- caller and callee conventions are both @fastcc@, the prototype
-- agrees exactly, and the call is non-variadic with the caller
-- return type (See Note [W275 Fastcc Musttail Sequences]).
lowerFastccSeq :: TailSite -> LlvmType -> LlvmValue -> [LlvmValue] -> Int -> Either String [LlvmInst]
lowerFastccSeq = lowerCcTailSeq "fastcc" CCFast

-- Note [W275 Fastcc Musttail Sequences]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @tailcc@ and @fastcc@ guaranteed tail jumps share one emitter:
-- LLVM 21 requires the @musttail@ call convention to equal the
-- enclosing frame convention, so the pair (caller cc, callee cc)
-- must be uniformly @tailcc@ or uniformly @fastcc@ -- a mixed pair
-- is refused here instead of failing the external verifier.
lowerCcTailSeq :: String -> CallConv -> TailSite -> LlvmType -> LlvmValue -> [LlvmValue] -> Int -> Either String [LlvmInst]
lowerCcTailSeq what cc site ft callee args resultTmp
  | not (tsTailPos site) =
      Left ("MstgToLlvm: " ++ what ++ " musttail outside tail position")
  | tsSpillsStack site =
      Left ("MstgToLlvm: " ++ what ++ " musttail crosses a caller-stack spill")
  | tsVararg site =
      Left ("MstgToLlvm: " ++ what ++ " musttail call to a variadic function type")
  | tsCallerCc site /= cc =
      Left ("MstgToLlvm: " ++ what ++ " musttail needs a " ++ what
        ++ " caller, got: " ++ show (tsCallerCc site))
  | tsCalleeCc site /= cc =
      Left ("MstgToLlvm: " ++ what ++ " musttail needs a " ++ what
        ++ " callee, got: " ++ show (tsCalleeCc site))
  | not (tsProtoMatch site) =
      Left ("MstgToLlvm: " ++ what ++ " musttail without exact prototype agreement")
  | otherwise = case ft of
      TyFun ret params vararg
        | vararg ->
            Left ("MstgToLlvm: " ++ what ++ " musttail call to a variadic function type")
        | ret /= tsCallerRet site ->
            Left ("MstgToLlvm: " ++ what ++ " musttail return type disagrees with caller")
        | length args /= length params ->
            Left ("MstgToLlvm: " ++ what ++ " musttail arity disagrees: prototype needs "
              ++ show (length params) ++ " args, got " ++ show (length args))
        | otherwise ->
            Right [ICall TailMustTail cc ft callee args []
                  , musttailRetInst ret resultTmp]
      _ -> Left ("MstgToLlvm: " ++ what ++ " musttail call with a non-function type")
  where
    -- Note [W289 Musttail Void and Ret-Type Discipline]: the
    -- carrying terminator spells the call's result lane exactly --
    -- a @void@ guaranteed tail jump ends in @ret void@
    -- ('IRet Nothing'), because a valued @ret@ of type @void@
    -- encodes a return-with-operand the LLVM verifier rejects,
    -- and the call produces no SSA result for 'resultTmp' to name.
    -- A non-void jump keeps the valued @ret@ of the call result.
    -- 'auditTailccFrames' (below) and 'retLaneDetail' in
    -- 'BitcodeLinter' refuse the mismatched shapes fail-closed at
    -- audit\/lint time instead of at the external verifier. The
    -- pre-W289 emitter spelled even a @void@ jump as
    -- @IRet (Just (TyVoid, _))@, which 'carriesRet' then accepted
    -- by return-type equality alone.
    musttailRetInst :: LlvmType -> Int -> LlvmInst
    musttailRetInst ret rtmp = case ret of
      TyVoid -> IRet Nothing
      _ -> IRet (Just (ret, ValTmp rtmp))

-- | Fail-closed audit over a whole module (See Note [W271 Float
-- Conversions, Heap Closures and Fastcc/Tailcc]): @sitofp@\/
-- @uitofp@ destinations are float lanes, @fptosi@\/@fptoui@
-- destinations are integer lanes, constant float bitcasts pair
-- @double@ with @i64@ and @float@ with @i32@, @musttail@ @tailcc@
-- calls sit in @tailcc@ callers, and no heap store moves a
-- non-value type. 'Nothing' when clean.
auditFloatHeapClosureCc :: LlvmModule -> Maybe String
auditFloatHeapClosureCc m =
  case auditStackBounds m of
    Just e -> Just e
    Nothing -> case auditTailccFrames m of
      Just e -> Just e
      Nothing -> case auditDirectWorkers m of
        Just e -> Just e
        Nothing -> firstJustMay [ auditFunc f | f <- modFuncs m ]
  where
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditFunc f = case funBody f of
      Nothing -> Nothing
      Just blocks ->
        firstJustMay [ auditInst f inst
                     | blk <- blocks, inst <- blockInsts blk ]
    auditInst f inst = case inst of
      ICast CSIToFP _ dest
        | not (isFloatLaneType dest) ->
            Just ("MstgToLlvm: sitofp destination must be float/double, got: "
              ++ show dest)
      ICast CUIToFP _ dest
        | not (isFloatLaneType dest) ->
            Just ("MstgToLlvm: uitofp destination must be float/double, got: "
              ++ show dest)
      ICast CFPToSI _ dest
        | not (isIntLane dest) ->
            Just ("MstgToLlvm: fptosi destination must be integer, got: "
              ++ show dest)
      ICast CFPToUI _ dest
        | not (isIntLane dest) ->
            Just ("MstgToLlvm: fptoui destination must be integer, got: "
              ++ show dest)
      ICast CBitCast val dest -> auditBitcast val dest
      ICall TailMustTail CCTail _ _ _ _
        | funCallConv f /= CCTail ->
            Just ("MstgToLlvm: musttail tailcc call from non-tailcc caller "
              ++ funName f ++ ": " ++ show (funCallConv f))
      IStore (ValConstTy ty _) _ _ _
        | not (validAbiType ty) ->
            Just ("MstgToLlvm: heap closure store of non-value type: "
              ++ show ty)
      _ -> Nothing
    auditBitcast val dest = case (val, dest) of
      (ValConst (ConstDouble _), TyInt w)
        | w /= 64 ->
            Just ("MstgToLlvm: bitcast double destination must be i64, got: "
              ++ show dest)
      (ValConst (ConstFloat _), TyInt w)
        | w /= 32 ->
            Just ("MstgToLlvm: bitcast float destination must be i32, got: "
              ++ show dest)
      (ValConst (ConstInt (TyInt 32) _), TyDouble) ->
        Just "MstgToLlvm: bitcast i32 destination must be float, got: double"
      (ValConst (ConstInt (TyInt 64) _), TyFloat) ->
        Just "MstgToLlvm: bitcast i64 destination must be double, got: float"
      _ -> Nothing

-- Note [W273 Tailcc Mutual Recursion and Frame Invariants]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- User functions (top-level, self-tail loop functions, outlined
-- locals and apply trampolines) are emitted @tailcc@, never
-- @fastcc@: @tailcc@ preserves every callee-saved register and
-- guarantees the frame-reusing jump that deep /mutual/ tail
-- recursion needs for O(1) native stack ('INV-STACK-001'), where a
-- @fastcc@ @tail@ hint is best-effort only. Runtime helpers stay
-- @fastcc@ (they are called, never tail-jumped to, from user code).
-- 'auditTailccFrames' pins the frame invariants the LLVM 21
-- verifier enforces on every @musttail@ site, fail-closed at
-- encode time instead: the call convention equals the enclosing
-- function's (so a @musttail@ @tailcc@ jump sits only in a
-- @tailcc@ frame and a @musttail@ @fastcc@ pair stays paired),
-- the very next instruction is the carrying @ret@ of the call's
-- result type, and the callee is non-variadic. It also refuses
-- @llvm.experimental.stackmap@\/@gc.statepoint@ calls anywhere:
-- those intrinsics need variadic declarations the writer cannot
-- emit (See Note [Vararg Declaration Gap]), and @tailcc@ frames
-- are frameless by construction -- live roots cross them through
-- the spill-slot ABI ('resolveRoots'), never a stackmap, so a
-- stackmap shape here could only fail the external verifier.
-- Wired into 'auditFloatHeapClosureCc', which
-- @lowerDocWithLayoutTarget@ runs over every lowered module.

-- | Fail-closed @tailcc@ frame audit (See Note [W273 Tailcc Mutual
-- Recursion and Frame Invariants]): 'Nothing' when every
-- @musttail@ site honors its frame and no stackmap\/statepoint
-- call appears.
auditTailccFrames :: LlvmModule -> Maybe String
auditTailccFrames m =
  firstJustMay [auditFunc f | f <- modFuncs m]
  where
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditFunc f = case funBody f of
      Nothing -> Nothing
      Just blocks -> firstJustMay (goBlocks 0 blocks)
      where
        -- Result indices are function-wide (the writer's numbering):
        -- thread the running count across blocks so the carried
        -- value check names this call's own temporary (W291).
        goBlocks _ [] = []
        goBlocks rid (blk : rest) =
          auditBlock rid f blk
            : goBlocks (rid + countResults (blockInsts blk)) rest
        countResults insts = length (filter producesResult insts)
    auditBlock rid f blk =
      firstJustMay [auditInst mrid f inst nxt nxt2
                   | (mrid, inst, nxt, nxt2) <- instTriples rid (blockInsts blk)]
    -- | Each instruction with its result index (if it produces one)
    -- and the two successors in its block (W291).
    instTriples :: Int -> [LlvmInst]
                -> [(Maybe Int, LlvmInst, Maybe LlvmInst, Maybe LlvmInst)]
    instTriples start insts = go start insts
      where
        go _ [] = []
        go rid (i : is) =
          (if producesResult i then Just rid else Nothing
          , i, nextAt 0 is, nextAt 1 is)
            : go (if producesResult i then rid + 1 else rid) is
        nextAt :: Int -> [LlvmInst] -> Maybe LlvmInst
        nextAt _ [] = Nothing
        nextAt 0 (j : _) = Just j
        nextAt n (_ : js) = nextAt (n - 1) js
    auditInst mrid f inst nxt nxt2 = case inst of
      ICall TailMustTail cc ft callee _ _ ->
        auditMustTail f cc ft callee mrid nxt nxt2
      ICall _ _ _ (ValGlobal name) _ _
        | isStackmapName name ->
            Just ("MstgToLlvm: stackmap/statepoint call refused in "
              ++ funName f ++ ": " ++ name
              ++ " (frameless tailcc frames spill roots; see Note [W273 Tailcc Mutual Recursion and Frame Invariants])")
      _ -> Nothing
    auditMustTail f cc ft callee mrid nxt nxt2
      | cc /= funCallConv f =
          Just ("MstgToLlvm: musttail tailcc/fastcc call convention disagrees with caller frame "
            ++ funName f ++ ": call " ++ show cc
            ++ " /= frame " ++ show (funCallConv f))
      | otherwise = case ft of
          TyFun ret _ vararg
            | vararg ->
                Just "MstgToLlvm: musttail call to a variadic function type"
            | not (carriesRet ret mrid nxt nxt2) ->
                Just ("MstgToLlvm: musttail call in " ++ funName f
                  ++ " is not followed by a carrying ret: " ++ show callee)
            | otherwise -> Nothing
          _ -> Just "MstgToLlvm: musttail call with a non-function type"
    -- See Note [W289 Musttail Void and Ret-Type Discipline]: a
    -- @void@ jump is carried only by @ret void@, never a valued
    -- @ret@ whose type happens to equal @void@.
    -- Note [W291 Musttail Bitcast Lane and Carried Identity]: the
    -- carrying @ret@ must carry the call's own result temporary
    -- ('mrid'), or one @bitcast@ to the call's return type must
    -- consume that temporary and be what the @ret@ carries -- the
    -- two lanes the writer's validity pass admits (a bitcast does
    -- not rescue mismatched return types at LLVM 21). The pre-W291
    -- audit compared only the @ret@ type, so a same-typed argument
    -- or earlier temporary passed here and failed at the writer;
    -- this mirrors 'retLaneDetail' in 'BitcodeLinter'.
    carriesRet TyVoid _ (Just (IRet Nothing)) _ = True
    carriesRet TyVoid _ _ _ = False
    carriesRet ret mrid (Just (IRet (Just (rty, v)))) _ =
      rty == ret && isCallTmp mrid v
    carriesRet ret mrid (Just (ICast CBitCast arg dest))
      (Just (IRet (Just (rty, v)))) =
        dest == ret && rty == dest && isCallTmp mrid arg && isBcTmp mrid v
    carriesRet _ _ _ _ = False
    isCallTmp (Just rid) v = v == ValTmp rid
    isCallTmp Nothing _ = False
    isBcTmp (Just rid) v = v == ValTmp (rid + 1)
    isBcTmp Nothing _ = False
    isStackmapName name =
      "llvm.experimental.stackmap" `isPrefixOf` name
        || "llvm.experimental.gc.statepoint" `isPrefixOf` name

-- Note [W278 Direct Fastcc Workers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A recursive arithmetic loop (the unboxed @Int#@\/@Word64#@\/float
-- workers GHC's worker\/wrapper split leaves behind) needs no heap
-- closure per iteration: the callee is a static code label, every
-- argument already travels unboxed in a register, and the tail jump
-- can reuse the caller frame. 'DirectWorkerSpec' pins that shape --
-- a non-empty static label, only unboxed scalar (@i1@..@i64@,
-- @float@, @double@) parameters, and a scalar-or-@void@ result;
-- any pointer\/struct\/function lane (a boxed value, the @%cap@
-- root, or a packed @%overflow@ struct) refuses, because such a
-- worker is not a closure-free arithmetic loop.
-- 'lowerDirectWorkerSeq' emits the guaranteed jump through
-- 'lowerFastccSeq': a @musttail@ @fastcc@ call to the static global
-- immediately followed by its carrying @ret@, so LLVM 21's verifier
-- frame-reuses it (O(1) native stack) with zero @mstg.alloc@ traffic
-- for the call itself. An indirect closure\/PAP callee, a label
-- drift, or an arity drift refuses instead of emitting a call the
-- verifier would reject. 'auditDirectWorkers' -- wired into
-- 'auditFloatHeapClosureCc', which @lowerDocWithLayoutTarget@ runs
-- over every canonicalized module -- refuses a @musttail@ @fastcc@
-- site naming a non-global callee, carrying a boxed prototype lane,
-- sitting outside a @fastcc@ frame, or sharing a function body with
-- a @mstg.alloc@ closure allocation: the corrupt shapes that encode
-- cleanly yet would either fail @opt -passes=verify@ or silently
-- reintroduce per-iteration closure allocation. Mixed-convention
-- pairs (a @fastcc@ worker tail-calling a @tailcc@ callee or the
-- reverse) never reach @musttail@ here: 'lowerFastccSeq' refuses
-- them and callers fall back to a plain @tail@ hint. The first real
-- emitter is @mstg.wordPowLoop@ in
-- 'MstgToLlvmBitcode' (a @fastcc@ runtime helper whose recursive
-- arithmetic loop now tail-jumps through 'lowerDirectWorkerSeq');
-- user functions keep @tailcc@ (See Note [W273 Tailcc Mutual
-- Recursion and Frame Invariants]) and their uniform direct jumps
-- carry @musttail@ @tailcc@ with the same no-closure shape, pinned
-- by @isDirectWorkerSig@ there.

-- | One unboxed direct static worker shape: the static code label
-- plus its pinned @(return, parameters)@ lanes.
data DirectWorkerSpec = DirectWorkerSpec
  { dwCode   :: !String
  , dwRet    :: !LlvmType
  , dwParams :: ![LlvmType]
  } deriving (Eq, Show)

-- | Whether a lane travels unboxed in a register for a direct
-- worker: a machine integer, @float@, or @double@ -- never a
-- pointer, aggregate, or function type.
directWorkerTyOk :: LlvmType -> Bool
directWorkerTyOk ty = case ty of
  TyInt w -> w >= 1 && w <= 64
  TyFloat -> True
  TyDouble -> True
  _ -> False

-- | Validate a direct-worker spec: a non-empty static label, only
-- unboxed scalar parameters, and a scalar-or-@void@ result.
validateDirectWorker :: DirectWorkerSpec -> Either String ()
validateDirectWorker spec
  | null (dwCode spec) =
      Left "MstgToLlvm: direct worker with an empty static code label"
  | otherwise = case filter (not . directWorkerTyOk) (dwParams spec) of
      (bad : _) ->
        Left ("MstgToLlvm: direct worker boxed/non-scalar parameter lane: "
          ++ show bad)
      [] | dwRet spec == TyVoid -> Right ()
         | directWorkerTyOk (dwRet spec) -> Right ()
         | otherwise ->
             Left ("MstgToLlvm: direct worker boxed/non-scalar result lane: "
               ++ show (dwRet spec))

-- | Lower a guaranteed direct-worker tail jump (See Note [W278
-- Direct Fastcc Workers]): the @musttail@ @fastcc@ call to the
-- static global named by the spec, immediately followed by the
-- carrying @ret@. Fails closed on an invalid spec, a non-global
-- (closure\/PAP\/indirect) callee, a label drift against the spec,
-- or any 'lowerFastccSeq' refusal (non-tail position, caller-stack
-- spill, convention or prototype disagreement, variadic type) --
-- no closure is allocated for the call itself on the good path.
lowerDirectWorkerSeq
  :: TailSite -> DirectWorkerSpec -> LlvmValue -> [LlvmValue] -> Int
  -> Either String [LlvmInst]
lowerDirectWorkerSeq site spec callee args resultTmp =
  case validateDirectWorker spec of
    Left e -> Left e
    Right () -> case callee of
      ValGlobal name
        | name /= dwCode spec ->
            Left ("MstgToLlvm: direct worker label drift: spec "
              ++ dwCode spec ++ " /= callee " ++ name)
        | otherwise ->
            lowerFastccSeq site
              (TyFun (dwRet spec) (dwParams spec) False)
              callee args resultTmp
      _ ->
        Left ("MstgToLlvm: direct worker musttail needs a static global "
          ++ "callee, got indirect/closure callee: " ++ show callee)

-- | Fail-closed direct-worker audit (See Note [W278 Direct Fastcc
-- Workers]): every @musttail@ @fastcc@ site targets a static global
-- with an all-unboxed prototype from inside a @fastcc@ frame whose
-- body allocates no closure (@mstg.alloc@). 'Nothing' when clean.
auditDirectWorkers :: LlvmModule -> Maybe String
auditDirectWorkers m =
  firstJustMay [auditFunc f | f <- modFuncs m]
  where
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditFunc f = case funBody f of
      Nothing -> Nothing
      Just blocks -> case firstJustMay
            [auditInst f inst | blk <- blocks, inst <- blockInsts blk] of
        Just e -> Just e
        Nothing -> auditAlloc f blocks
    auditAlloc f blocks
      | any isAllocCall [inst | blk <- blocks, inst <- blockInsts blk]
          && any isMustTailFastcc [inst | blk <- blocks, inst <- blockInsts blk] =
          Just ("MstgToLlvm: direct worker in " ++ funName f
            ++ " allocates a closure (mstg.alloc) beside a musttail fastcc call")
      | otherwise = Nothing
    isAllocCall (ICall _ _ _ (ValGlobal "mstg.alloc") _ _) = True
    isAllocCall _ = False
    isMustTailFastcc (ICall TailMustTail CCFast _ _ _ _) = True
    isMustTailFastcc _ = False
    auditInst f inst = case inst of
      ICall TailMustTail CCFast ft callee _ _
        | funCallConv f /= CCFast ->
            Just ("MstgToLlvm: direct worker musttail fastcc call in "
              ++ funName f ++ " outside a fastcc frame: "
              ++ show (funCallConv f))
        | otherwise -> case callee of
            ValGlobal {} -> auditProto f ft callee
            _ -> Just ("MstgToLlvm: direct worker musttail call to a "
              ++ "non-static (closure/indirect) callee in " ++ funName f
              ++ ": " ++ show callee)
      _ -> Nothing
    auditProto f ft callee = case ft of
      TyFun ret params vararg
        | vararg ->
            Just "MstgToLlvm: direct worker musttail call to a variadic function type"
        | (bad : _) <- filter (not . directWorkerTyOk) params ->
            Just ("MstgToLlvm: direct worker musttail prototype has a "
              ++ "boxed/non-scalar parameter lane in " ++ funName f
              ++ ": " ++ show bad)
        | ret /= TyVoid && not (directWorkerTyOk ret) ->
            Just ("MstgToLlvm: direct worker musttail prototype has a "
              ++ "boxed/non-scalar result lane in " ++ funName f
              ++ ": " ++ show ret)
        | otherwise -> Nothing
      _ -> Just ("MstgToLlvm: direct worker musttail call with a "
        ++ "non-function type in " ++ funName f ++ ": " ++ show callee)

-- Note [W279 Vector/SIMD and Sub-Word Memory Ops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three lanes the earlier tables left unnamed. (1) The signed
-- raw-address byte lane: 'indexInt8OffAddr#'\/@readInt8OffAddr#@\/
-- @writeInt8OffAddr#@ ride the same @i8@ GEP lane as the unsigned
-- 'AddrIndexWord8' family (See Note [Address Byte Lane] in
-- 'MstgToLlvmBitcode': a true byte offset, no word-0 count header),
-- but the loaded byte zero-extends exactly like the @ByteArray#@
-- byte lane there -- sign lives in the conversions, never in the
-- lane -- so a @0xFF@ byte reads back as @255@ on the @i64@ rep.
-- (2) The 64-bit word lane over a mutable byte array:
-- @writeWord64Array#@ stores one @i64@ at payload byte offset
-- @8 + 8*index@ (word-0 count header, then word slots), the slot
-- 'lowerWriteWordLane' in the bitcode lowering stores through; the
-- 'ByteArrayPrimop' table now names the read\/index siblings.
-- (3) 128-bit SIMD vectors: GHC 9.14 spells the lanes
-- @Int8X16#@\u2026@Int64X2#@, @Word8X16#@\u2026@Word64X2#@,
-- @FloatX4#@ and @DoubleX2#@ with @plus@\/@minus@\/@times@\/
-- @divide@\/@and@\/@or@\/@xor@\/@negate@ prefixes and a
-- @broadcast@ form. 'simd128PrimopByName' is total: unknown
-- spellings, non-128 lanes (e.g. @Int32X8#@, @DoubleX4#@) and
-- lane\/operator mismatches (@divideInt32X4#@) are 'Nothing',
-- never a silent scalar default. Broadcast lowers as
-- @insertelement zero, scalar, 0@ then @shufflevector@ with the
-- all-zero index mask, which LLVM accepts on every 128-bit lane.
-- 'auditSimd128' -- reached from 'auditFloatWideTail' -- refuses a
-- zero-count vector binop, a vector binop on a non-scalar element,
-- and a shuffle whose mask constant is not all zeros (the
-- broadcast shape is the only shuffle this lane emits).
-- Mask/result-width agreement is left to the LLVM verifier.

-- | Lower @indexInt8OffAddr#@: @i8@ GEP, @i8@ load, zero-extend
-- to the @i64@ rep (the byte-lane rule above). @baseTmp@ is the
-- GEP result index; the load and extend follow it. Fail-closed
-- unless the base travels on the pointer lane.
lowerIndexInt8OffAddr :: LlvmType -> LlvmValue -> LlvmValue -> Int -> Either String [LlvmInst]
lowerIndexInt8OffAddr TyPtr base off baseTmp =
  Right [ IGetElementPtr True (TyInt 8) base [off]
        , ILoad (TyInt 8) (ValTmp baseTmp) Nothing False
        , ICast CZExt (ValTmp (baseTmp + 1)) (TyInt 64) ]
lowerIndexInt8OffAddr ty _ _ _ =
  Left ("MstgToLlvm: indexInt8OffAddr# needs a pointer base lane, got: " ++ show ty)

-- | Lower @writeInt8OffAddr#@: @i8@ GEP then store of the @i8@
-- value (callers truncate to @i8@ first, as the byte lane does).
-- Fail-closed unless the base travels on the pointer lane.
lowerWriteInt8OffAddr :: LlvmType -> LlvmValue -> LlvmValue -> LlvmValue -> Int -> Either String [LlvmInst]
lowerWriteInt8OffAddr TyPtr base off val baseTmp =
  Right [ IGetElementPtr True (TyInt 8) base [off]
        , IStore val (ValTmp baseTmp) Nothing False ]
lowerWriteInt8OffAddr ty _ _ _ _ =
  Left ("MstgToLlvm: writeInt8OffAddr# needs a pointer base lane, got: " ++ show ty)

-- | Lower @writeWord64Array#@: store one @i64@ at payload byte
-- @8 + 8*index@ of a mutable byte array (word-0 count header).
-- @baseTmp@ is the @mul@ result index; @add@, GEP follow it.
-- Fail-closed unless the buffer travels on the pointer lane.
lowerWriteWord64Array :: LlvmType -> LlvmValue -> LlvmValue -> LlvmValue -> Int -> Either String [LlvmInst]
lowerWriteWord64Array TyPtr buf idx val baseTmp =
  Right [ IBinop BMul [] (TyInt 64) idx (ValConst (ConstInt (TyInt 64) 8))
        , IBinop BAdd [] (TyInt 64) (ValTmp baseTmp) (ValConst (ConstInt (TyInt 64) 8))
        , IGetElementPtr True (TyInt 8) buf [ValTmp (baseTmp + 1)]
        , IStore val (ValTmp (baseTmp + 2)) Nothing False ]
lowerWriteWord64Array ty _ _ _ _ =
  Left ("MstgToLlvm: writeWord64Array# needs a pointer buffer lane, got: " ++ show ty)

-- | One 128-bit SIMD primop shape.
data Simd128Primop
  = SimdBinop !Binop
  | SimdNegate
  | SimdBroadcast
  deriving (Eq, Show)

simd128Lanes :: [(String, LlvmType)]
simd128Lanes =
  [ ("Int8X16", TyVector 16 (TyInt 8)), ("Int16X8", TyVector 8 (TyInt 16))
  , ("Int32X4", TyVector 4 (TyInt 32)), ("Int64X2", TyVector 2 (TyInt 64))
  , ("Word8X16", TyVector 16 (TyInt 8)), ("Word16X8", TyVector 8 (TyInt 16))
  , ("Word32X4", TyVector 4 (TyInt 32)), ("Word64X2", TyVector 2 (TyInt 64))
  , ("FloatX4", TyVector 4 TyFloat), ("DoubleX2", TyVector 2 TyDouble)
  ]

-- | Resolve an operator prefix at a lane: 'plus'\/@minus@\/@times@
-- take the integer or float opcode by lane, @divide@ is float-only,
-- @and@\/@or@\/@xor@ integer-only, the rest are lane-uniform.
simd128ResolveOp :: String -> Bool -> Maybe Simd128Primop
simd128ResolveOp op floatLane = case (op, floatLane) of
  ("plus", True) -> Just (SimdBinop BFAdd)
  ("plus", False) -> Just (SimdBinop BAdd)
  ("minus", True) -> Just (SimdBinop BFSub)
  ("minus", False) -> Just (SimdBinop BSub)
  ("times", True) -> Just (SimdBinop BFMul)
  ("times", False) -> Just (SimdBinop BMul)
  ("divide", True) -> Just (SimdBinop BFDiv)
  ("and", False) -> Just (SimdBinop BAnd)
  ("or", False) -> Just (SimdBinop BOr)
  ("xor", False) -> Just (SimdBinop BXor)
  ("negate", _) -> Just SimdNegate
  ("broadcast", _) -> Just SimdBroadcast
  _ -> Nothing

simd128ElemBits :: LlvmType -> Maybe Int
simd128ElemBits (TyInt w) = Just w
simd128ElemBits TyFloat = Just 32
simd128ElemBits TyDouble = Just 64
simd128ElemBits _ = Nothing

-- | Whether the type is a 128-bit vector of scalar lanes.
isSimd128Type :: LlvmType -> Bool
isSimd128Type (TyVector n e) = case simd128ElemBits e of
  Just bits -> n >= 1 && toInteger n * toInteger bits == 128
  Nothing -> False
isSimd128Type _ = False

-- | Validate a 128-bit SIMD lane, refusing scalars, aggregates
-- and vectors of any other total width.
validateSimd128Type :: LlvmType -> Either String ()
validateSimd128Type ty
  | isSimd128Type ty = Right ()
  | otherwise = Left ("MstgToLlvm: not a 128-bit SIMD vector type: " ++ show ty)

-- | Classify a GHC 128-bit SIMD primop spelling with its lane;
-- 'Nothing' for unknown spellings, non-128 lanes, and
-- lane\/operator mismatches (integer @divide@, float @and@).
simd128PrimopByName :: String -> Maybe (LlvmType, Simd128Primop)
simd128PrimopByName name = case matches of
  ((laneName, lane) : _) -> case simd128ResolveOp opName (isFloatLaneType lane) of
    Nothing -> Nothing
    Just prim -> Just (lane, prim)
    where
      opName = take (length name - length laneName - 1) name
  [] -> Nothing
  where
    -- The lane is the known @<Elem>X<N>@ suffix before the @#@.
    matches = [ (lname, ty) | (lname, ty) <- simd128Lanes
                            , (lname ++ "#") `isSuffixOf` name ]

-- | Lower one 128-bit vector binary op, failing closed on a
-- non-128 lane or a float\/integer operator mismatch.
lowerSimd128Binop :: LlvmType -> Binop -> LlvmValue -> LlvmValue -> Either String LlvmInst
lowerSimd128Binop ty op a b = case validateSimd128Type ty of
  Left e -> Left e
  Right () -> case (ty, isFloatBinop op, isIntBinop op) of
    (TyVector _ e, True, _)
      | isFloatLaneType e -> Right (IBinop op [] ty a b)
    (TyVector _ e, _, True)
      | not (isFloatLaneType e) -> Right (IBinop op [] ty a b)
    _ -> Left ("MstgToLlvm: SIMD128 binop " ++ show op ++ " on mismatched lane: " ++ show ty)

-- | Lower 128-bit vector negation: @fneg@ on float lanes,
-- @sub zero, x@ on integer lanes.
lowerSimd128Negate :: LlvmType -> LlvmValue -> Either String LlvmInst
lowerSimd128Negate ty a = case validateSimd128Type ty of
  Left e -> Left e
  Right () -> case ty of
    TyVector _ e
      | isFloatLaneType e -> Right (IFNeg ty a)
      | otherwise -> Right (IBinop BSub [] ty (ValConst (simd128Zero ty)) a)
    _ -> Left ("MstgToLlvm: SIMD128 negate on non-vector lane: " ++ show ty)

simd128Zero :: LlvmType -> LlvmConst
simd128Zero (TyVector n e) = ConstVector (replicate (fromIntegral n) zeroElem)
  where
    zeroElem = case e of
      TyInt w -> ConstInt (TyInt w) 0
      TyFloat -> ConstFloat 0
      TyDouble -> ConstDouble 0
      _ -> ConstNull
simd128Zero _ = ConstNull

-- | Lower a 128-bit broadcast: @insertelement@ the scalar at
-- lane 0 of the zero vector, then @shufflevector@ it across all
-- lanes with the all-zero mask. @baseTmp@ is the insertelement
-- result index.
lowerSimd128Broadcast :: LlvmType -> LlvmValue -> Int -> Either String [LlvmInst]
lowerSimd128Broadcast ty scalar baseTmp = case validateSimd128Type ty of
  Left e -> Left e
  Right () -> Right
    [ IInsertElement (ValConstTy ty ConstZeroInit) scalar (ValConst (ConstInt (TyInt 32) 0))
    , IShuffleVector (ValTmp baseTmp) (ValTmp baseTmp)
        (ValConst (ConstVector (replicate count0 (ConstInt (TyInt 32) 0)))) ]
  where
    count0 = case ty of
      TyVector n _ -> fromIntegral n
      _ -> 0

-- | Fail-closed SIMD audit (See Note [W279 Vector/SIMD and
-- Sub-Word Memory Ops]): a vector binop\/fneg on a zero-count
-- vector or a non-scalar element lane refuses, as does a
-- @shufflevector@ whose constant mask is not all zeros (a
-- broadcast mask smuggled into a non-broadcast shuffle) or has
-- an empty lane list. 'Nothing' when clean.
auditSimd128 :: LlvmModule -> Maybe String
auditSimd128 m = firstJustMay [ auditFunc f | f <- modFuncs m ]
  where
    firstJustMay [] = Nothing
    firstJustMay (Just e : _) = Just e
    firstJustMay (Nothing : rest) = firstJustMay rest
    auditFunc f = case funBody f of
      Nothing -> Nothing
      Just blocks -> firstJustMay [ auditInst inst
                                  | blk <- blocks, inst <- blockInsts blk ]
    auditInst inst = case inst of
      IBinop _ _ ty _ _ -> auditVecTy ty
      IFNeg ty _ -> auditVecTy ty
      IShuffleVector _ _ (ValConst (ConstVector mask)) ->
        case mask of
          [] -> Just "MstgToLlvm: shufflevector with an empty mask"
          _ | all isZeroIdx mask -> Nothing
            | otherwise -> Just "MstgToLlvm: shufflevector mask is not a broadcast (all-zero) mask"
      _ -> Nothing
    isZeroIdx (ConstInt _ 0) = True
    isZeroIdx _ = False
    auditVecTy (TyVector 0 _) =
      Just "MstgToLlvm: vector binop on a zero-count vector"
    auditVecTy (TyVector _ e)
      | isScalarElem e = Nothing
      | otherwise =
          Just ("MstgToLlvm: vector binop on non-scalar element lane: " ++ show e)
    auditVecTy _ = Nothing
    isScalarElem TyFloat = True
    isScalarElem TyDouble = True
    isScalarElem (TyInt w) = w >= 1
    isScalarElem _ = False
