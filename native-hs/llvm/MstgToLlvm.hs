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
  , CallbackSpec (..)
  , callbackStub
  , adjustorStub
  , FpEvent (..)
  , auditForeignPtrTrace
  , validateCatchArity
  , checkForeignDrift
  , CallClass (..)
  , isSafePoint
  , isInterruptible
  , asyncDeliverable
  , MaskState (..)
  , maskStep
  , auditMaskBalance
  , TailSite (..)
  , classifyTail
  , GcRootsMode (..)
  , RootSite (..)
  , RootStrategy (..)
  , selectRoots
  , strategyEncodable
  , resolveRoots
  , auditTier3
  , ByteArrayPrimop (..)
  , byteArrayPrimopByName
  , isMutableByteArrayPrimop
  , validateByteArraySize
  , validateShiftAmount
  , auditShiftAndIntWidths
  ) where

import LlvmBitcodeAst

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
auditForeignPtrTrace events = case foldl' step (False, False, Nothing) events of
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

-- | Fold one primop name into the masking state (total: unknown
-- primops leave the state unchanged, See Note [Async Masking]).
maskStep :: MaskState -> String -> MaskState
maskStep _ "maskAsyncExceptions#" = Masked
maskStep _ "unmaskAsyncExceptions#" = Unmasked
maskStep s _ = s

-- | Check a primop trace for balanced masking regions: 'Nothing' when
-- every @unmask@ closes an open @mask@ region and no region is left
-- open, otherwise the fail-closed refusal.
auditMaskBalance :: [String] -> Maybe String
auditMaskBalance prims = case foldl' step (0 :: Int, Nothing) prims of
  (_, Just err) -> Just err
  (depth, Nothing)
    | depth == 0 -> Nothing
    | otherwise ->
        Just "MstgToLlvm: mask region left open at end of trace"
  where
    step :: (Int, Maybe String) -> String -> (Int, Maybe String)
    step (!depth, Just err) _ = (depth, Just err)
    step (!depth, Nothing) p
      | p == "maskAsyncExceptions#" = (depth + 1, Nothing)
      | p == "unmaskAsyncExceptions#" =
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

-- | The @ByteArray#@ primops this lane lowers (See Note
-- [W267-07 ByteArray and Shift Validation]).
data ByteArrayPrimop
  = BaNew
  | BaWriteInt8
  | BaIndexInt8
  | BaFreeze
  | BaSizeOf
  | BaGetSizeOfMutable
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Classify a primop spelling; 'Nothing' for any other primop.
byteArrayPrimopByName :: String -> Maybe ByteArrayPrimop
byteArrayPrimopByName "newByteArray#" = Just BaNew
byteArrayPrimopByName "writeInt8Array#" = Just BaWriteInt8
byteArrayPrimopByName "indexInt8Array#" = Just BaIndexInt8
byteArrayPrimopByName "unsafeFreezeByteArray#" = Just BaFreeze
byteArrayPrimopByName "sizeofByteArray#" = Just BaSizeOf
byteArrayPrimopByName "getSizeofMutableByteArray#" = Just BaGetSizeOfMutable
byteArrayPrimopByName _ = Nothing

-- | Whether the primop mutates a @MutableByteArray#@.
isMutableByteArrayPrimop :: ByteArrayPrimop -> Bool
isMutableByteArrayPrimop BaNew = True
isMutableByteArrayPrimop BaWriteInt8 = True
isMutableByteArrayPrimop BaFreeze = True
isMutableByteArrayPrimop BaIndexInt8 = False
isMutableByteArrayPrimop BaSizeOf = False
isMutableByteArrayPrimop BaGetSizeOfMutable = False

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
