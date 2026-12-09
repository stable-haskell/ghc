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
  ICall tk callCc ft callee _ _
    | isForeignCallee callee && cc == CcDirect ->
        Just ("MstgToLlvm: foreign callee presented as a direct call: "
          ++ show callee)
    | otherwise -> case ft of
        TyFun r _ va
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
