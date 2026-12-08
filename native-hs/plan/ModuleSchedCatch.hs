-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Catch-frame emission helpers for the @catch#@ terminal of the
-- scheduling spine family ('ModuleSchedSeq.TailCatch').
--
-- Every builder is a pure @FinishedOp@ sequence over the EXISTING opcode
-- vocabulary (no new @FinishedOp@ constructor, no new RTS interface):
-- the compiled push section, the pop-catch body and the nullary enter
-- mirror the qualified Java pipeline's @ExceptionFamily.emitCatch@,
-- @Codegen.catchPopFrame@ (incoming-lanes variant) and
-- @Codegen.enterNullary@ op-for-op.
--
-- The trampoline @Info@ load carries the module @infos@ table owner, so
-- this module hardcodes no owner: the caller supplies the complete
-- trampoline-load prefix (conventionally @FLoadRef 0@, @FGetField owner@
-- @\"infos\" \"[Lghcjvm\/rts\/Info;\"@, @FLdcInt@ index, @FArrayLoad@,
-- exactly as @Codegen.infoLoad@ emits it) and 'catchTrampolineIdx'
-- records which @infos@ index that prefix must load.
--
-- 'checkCatchPush' \/ 'checkCatchPop' \/ 'checkCatchEnter' \/
-- 'checkCatchTrampoline' pin the exact builder shapes: a wrong
-- receiver, a forged descriptor, a missing unwind step, a non-nullary
-- entry, a consumed-before-reserved register or a missing VOID marker
-- refuses with a named error before anything is spliced.
--
-- The @\<catch-handler\>@ trampoline body is 'catchTrampolineOps',
-- built only from admitted ops: @Fiber.reserve@ \/
-- @Fiber.reserveFailed@, @Fiber.takeR@ (which reads AND clears @r1@,
-- so no @aconst_null@ is needed), @ApplyFrame.voidFrame@ \/
-- @Fiber.pushInfo@ and @Apply.applyRef@. @Fiber.takeR(int)Object@
-- (@Fiber.java@), @ApplyFrame.voidFrame@ and @Apply.applyRef@ already
-- exist, so no new @FinishedOp@ constructor and no new RTS API is
-- introduced.
module ModuleSchedCatch
  ( CatchPush (..)
  , CatchTrampoline (..)
  , catchPushOps
  , catchPopOps
  , catchEnterOps
  , catchTrampolinePrefix
  , catchTrampolineOps
  , checkCatchPush
  , checkCatchPop
  , checkCatchEnter
  , checkCatchTrampoline
  ) where

import FinishedMethod

-- | Exact runtime triples this family needs, each verified against its
-- RTS\/compiler source. The writer admits these in the shared
-- validator; the builders below emit nothing else. NEEDS WRITER
-- ADMISSION before any method carrying these ops replays:
--
-- * @ghcjvm.rts.CatchFrame.pushCompiled(Lghcjvm\/rts\/Fiber;Lghcjvm\/rts\/Info;Ljava\/lang\/Object;I)Z@
--   (@CatchFrame.java@: single call installing the compiled 1W2REF
--   layout with an atomic 1W3R reserve; @ExceptionFamily.java@ builds
--   the descriptor with @MethodTypeDesc.of(CD_boolean, CD_FIBER,
--   CD_INFO, CD_Object, CD_int)@).
-- * @ghcjvm.rts.Fiber.mask:I@ getfield (@ExceptionFamily.java@:
--   @cb.getfield(CD_FIBER, \"mask\", CD_int)@ reads the CURRENT mask,
--   never a constant; bare @CatchFrame.push@ takes a direct @Info@
--   handler and is NOT interchangeable with a closure).
-- * @ghcjvm.rts.Fiber.reserveFailed()I@ (@Codegen.java@: the
--   reserve-failure branch shape shared with the reserve pattern).
-- * @ghcjvm.rts.Fiber.popR()Ljava\/lang\/Object;@ \/
--   @popW()J@ (@Codegen.java@: pop-catch unwind order).
-- * @ghcjvm.rts.Apply.applyVoid(Lghcjvm\/rts\/Fiber;Ljava\/lang\/Object;)I@
--   (@Codegen.java@: @MT_APPLY_VOID = MethodTypeDesc.of(CD_int,
--   CD_FIBER, CD_Object)@, entered via @enterNullary@).
fiber :: String
fiber = "ghcjvm.rts.Fiber"

catchFrame :: String
catchFrame = "ghcjvm.rts.CatchFrame"

applyClass :: String
applyClass = "ghcjvm.rts.Apply"

applyFrameClass :: String
applyFrameClass = "ghcjvm.rts.ApplyFrame"

maskField :: String
maskField = "mask"

-- | The compiled push site: which @infos@ index holds the
-- @\<catch-handler\>@ trampoline @Info@, which reference local holds
-- the handler closure, and which method-local label closes the
-- reserve-failure branch.
data CatchPush = CatchPush
  { catchTrampolineIdx :: Int
  , catchHandlerSlot :: Int
  , catchOkLabel :: String
  } deriving (Eq, Show)

-- | Push section mirror of @ExceptionFamily.emitCatch@: load the fiber,
-- run the caller-supplied trampoline @Info@ load (which must target
-- 'catchTrampolineIdx'), load the handler closure slot, load the fiber
-- and read the CURRENT @mask@, call
-- @CatchFrame.pushCompiled(Fiber,Info,Object,int)Z@, branch to the ok
-- label on success, else run the reserve-failure branch
-- (@aload@ fiber, @reserveFailed@, @ireturn@) and fall into the ok
-- label. The atomic 1W3R reserve inside @pushCompiled@ leaves no
-- partial frame on failure; masking is captured, never invented.
--
-- Parent call contract:
--
-- * Argument order and meaning: the trampoline @Info@ load prefix
--   first (conventionally 'catchTrampolinePrefix'), then the
--   'CatchPush' naming the trampoline @infos@ index, the handler
--   closure slot and the ok label. The prefix must leave exactly one
--   value (the trampoline @Info@) on the stack and load @FLdcInt
--   (catchTrampolineIdx push)@; 'checkCatchPush' refuses anything
--   else, including a forged index.
-- * Who allocates: the parent owns the handler closure local (a live
--   reference lane holding the @\e s -> ...@ closure of formal arity
--   2), the @\<catch-handler\>@ @infos@ index, and a fresh
--   method-local ok label. The mask is NEVER an argument: the
--   sequence reads the CURRENT @Fiber.mask@ itself, never a constant.
-- * Before\/after: the parent emits the return-frame push first
--   (non-tail @catch#@ only, per @ExceptionFamily.emitCatch@),
--   splices this section, then emits the pop-catch reserve \/
--   @pushInfo@ and the 'catchEnterOps' entry of the @io@ closure.
-- * MethodInfo rows: the emitted method references (but the helper
--   never allocates) the @\<catch-handler\>@ FUNCTION row at
--   @catchTrampolineIdx@ (formal arity 2 over 0W2R, saved 0W0R) and
--   the pop-catch RETURN_POINT row (incoming = result lanes, saved
--   0W0R); both rows are parent-allocated.
catchPushOps :: [FinishedOp] -> CatchPush -> [FinishedOp]
catchPushOps trampolineCode push =
  [FLoadRef 1] ++ trampolineCode
  ++ [ FLoadRef (catchHandlerSlot push)
     , FLoadRef 1, FGetField fiber maskField "I"
     , FInvokeStatic catchFrame "pushCompiled"
         "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"
     , FIfNe (catchOkLabel push)
     , FLoadRef 1
     , FInvokeVirtual fiber "reserveFailed" "()I"
     , FIReturn
     , FLabel (catchOkLabel push)
     ]

-- | Fixed pop-catch body: the incoming-lanes @catchPopFrame@
-- variant. Discards, in order, the pop-catch @Info@, the compiled
-- catch @Info@, the trampoline @Info@ and the handler closure (each
-- @aload@ fiber, @popR@, @pop@), then the saved mask word (@aload@
-- fiber, @popW@, @pop2@), loads @Abi.RETURN@ (2) and returns. Result
-- registers pass through untouched; the body touches only the Haskell
-- stack. Unwind pops the same slots in this order
-- (@CatchFrame.unwind@), and the handler installs with the exception
-- in @r[0]@ and the closure in @r[1]@ under the raise-context mask;
-- no new RTS API is introduced.
--
-- Parent call contract:
--
-- * Arguments: none; the shape is fixed because the compiled 1W3REF
--   layout is fixed. The parent instead declares the incoming result
--   lanes on the pop-catch RETURN_POINT 'MethodInfo' row so the
--   live-extent rule keeps in-flight results live; the body itself
--   never touches result registers. 'checkCatchPop' refuses a body
--   with a missing unwind step.
-- * Who allocates: the parent owns the pop-catch @infos@ index and
--   its RETURN_POINT row (incoming = @op.resultReps@ lanes, saved
--   0W0R).
-- * Before\/after: the parent emits the pop-catch reserve and
--   @pushInfo@ before this body; after the @Abi.RETURN@ the
--   continuation frame below resumes (or the caller, when @catch#@
--   was tail).
catchPopOps :: [FinishedOp]
catchPopOps =
  [ FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popW" "()J", FPop2
  , FLdcInt 2, FIReturn
  ]

-- | Nullary enter mirror of @Codegen.enterNullary@: the given code
-- loads the @io@ closure (conventionally @[FLoadRef slot]@), then
-- @aload@ fiber runs first, @Apply.applyVoid@ delivers the void step
-- and its status returns directly.
--
-- Parent call contract:
--
-- * Argument order and meaning: the single-element @io@ closure load
--   (conventionally @[FLoadRef slot]@). Exactly one closure load:
--   'checkCatchEnter' refuses an empty or multi-closure entry as
--   non-nullary, and a forged @applyVoid@ triple as a wrong receiver.
-- * Who allocates: the parent owns the @io@ closure local and the
--   enclosing method; the fiber (slot 1) is the fixed receiver.
-- * Before\/after: the parent emits the pop-catch reserve \/
--   @pushInfo@ before this tail; nothing follows the status return.
-- * MethodInfo rows: none beyond the parent's own method and the
--   @io@ closure's existing row.
catchEnterOps :: [FinishedOp] -> [FinishedOp]
catchEnterOps ioCode =
  [FLoadRef 1] ++ ioCode
  ++ [ FInvokeStatic applyClass "applyVoid"
         "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
     , FIReturn
     ]

-- | Trampoline @Info@ load prefix for a catch site: the exact
-- @Codegen.infoLoad@ shape (@aload@ 0, @getfield owner infos
-- @[Lghcjvm\/rts\/Info;@, @ldc@ index, @aaload@), leaving the
-- trampoline @Info@ on the stack.
--
-- Parent call contract:
--
-- * Argument order and meaning: the module @infos@ table owner first
--   (the @FGetField@ owner, conventionally @hs\/\<unit\>/\<module\>@),
--   then the @infos@ index of the @\<catch-handler\>@ trampoline
--   method. The result feeds 'catchPushOps' as its @trampolineCode@
--   argument, spliced between the leading @aload@ fiber and the
--   handler closure load with nothing in between.
-- * Who allocates: the parent registers the @\<catch-handler\>@
--   method in the module @infos@ table and owns the index; the SAME
--   index must appear in the 'CatchPush' (@catchTrampolineIdx@) the
--   parent passes to 'catchPushOps' \/ 'checkCatchPush', which refuses
--   a forged (mismatched) index.
-- * Before\/after: 'catchPushOps' emits @aload@ fiber before this
--   prefix and the handler closure load after it.
-- * MethodInfo rows: the prefix allocates no row, but the loaded
--   index must resolve to the parent-allocated @\<catch-handler\>@
--   FUNCTION row (formal arity 2 over 0W2R, saved 0W0R).
catchTrampolinePrefix :: String -> Int -> [FinishedOp]
catchTrampolinePrefix owner idx =
  [ FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  ]

-- | The @\<catch-handler\>@ trampoline locals: which reference local
-- banks the handler closure (incoming @r[1]@) and which banks the
-- exception value (incoming @r[0]@), plus the method-local label that
-- closes the VOID-marker reserve-failure branch.
data CatchTrampoline = CatchTrampoline
  { catchHandlerLocal :: Int
  , catchExceptionLocal :: Int
  , catchVoidOkLabel :: String
  } deriving (Eq, Show)

-- | Raise-path trampoline body mirror of
-- @Codegen.catchHandlerTrampoline@: the exception sits in @f.r[0]@ and
-- the Haskell handler closure in @f.r[1]@ (both unwind-sent, no stack
-- pop). The needed VOID marker is reserved BEFORE either incoming
-- register is consumed, so a reserve failure returns
-- @reserveFailed@ with @r0@\/@r1@ untouched; then @takeR(1)@ banks
-- the handler (reading and clearing @r1@ in one admitted op, which
-- is why no @aconst_null@ appears), @takeR(0)@ banks the exception,
-- the marker-only @voidFrame@ is pushed BEFORE the lane apply (the
-- handler is @\e s -> ...@ of formal arity 2, so the pending void
-- lives only in that frame), and @applyRef(Fiber, handler,
-- exception)@ runs with its status returned unchanged.
--
-- Parent call contract:
--
-- * Argument order and meaning: the single 'CatchTrampoline' naming
--   the handler local, the exception local and the void-ok label.
--   The two locals must be distinct reference locals (slot 2 or
--   above); 'checkCatchTrampoline' refuses overlapping or
--   receiver-clobbering slots.
-- * Who allocates: the parent owns both locals, the void-ok label and
--   the enclosing method, and files the body under the parent's
--   @\<catch-handler\>@ FUNCTION row (formal arity 2 over incoming
--   0W2R, saved 0W0R).
-- * Before\/after: the parent emits nothing before this body (the
--   incoming @r0@\/@r1@ ARE the entry state) and nothing after: the
--   @applyRef@ status returns directly.
-- * MethodInfo rows: the emitted method references only the parent's
--   own @\<catch-handler\>@ FUNCTION row (incoming 0W2R, formal 2,
--   saved 0W0R); the helper allocates no row.
catchTrampolineOps :: CatchTrampoline -> [FinishedOp]
catchTrampolineOps tramp =
  [ FLoadRef 1, FLdcInt 0, FLdcInt 1
  , FInvokeVirtual fiber "reserve" "(II)Z"
  , FIfNe (catchVoidOkLabel tramp)
  , FLoadRef 1
  , FInvokeVirtual fiber "reserveFailed" "()I"
  , FIReturn
  , FLabel (catchVoidOkLabel tramp)
  , FLoadRef 1, FLdcInt 1
  , FInvokeVirtual fiber "takeR" "(I)Ljava/lang/Object;"
  , FStoreRef (catchHandlerLocal tramp)
  , FLoadRef 1, FLdcInt 0
  , FInvokeVirtual fiber "takeR" "(I)Ljava/lang/Object;"
  , FStoreRef (catchExceptionLocal tramp)
  , FLoadRef 1
  , FInvokeStatic applyFrameClass "voidFrame" "()Lghcjvm/rts/Info;"
  , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef (catchHandlerLocal tramp)
  , FLoadRef (catchExceptionLocal tramp)
  , FInvokeStatic applyClass "applyRef"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
  , FIReturn
  ]

-- | Exact-shape check for a candidate push section against the
-- 'CatchPush' the parent intends to splice. Refuses a missing fiber
-- open, a missing handler closure load, a prefix that does not load
-- @catchTrampolineIdx@ (forged trampoline descriptor), a mask read
-- outside the CURRENT @Fiber.mask@ triple (wrong receiver or constant
-- mask), a forged @pushCompiled@ triple or ok-label mismatch, and a
-- malformed reserve-failure branch.
--
-- Parent call contract:
--
-- * Argument order and meaning: the candidate op section first, the
--   'CatchPush' it must satisfy second. Pure check only: it emits
--   nothing and never mutates.
-- * Who allocates: nothing; the parent allocates the closure slot,
--   trampoline index and ok label exactly as for 'catchPushOps' and
--   runs this check before splicing.
-- * Before\/after: the parent runs this check on the assembled
--   section; on @Right ()@ it splices the section where 'catchPushOps'
--   documents, on @Left@ it reports the named error and emits nothing.
-- * MethodInfo rows: none; the check only names the rows 'catchPushOps'
--   references.
-- | Total last-element probe over an op section: explicit recursion,
-- never partial 'last' (INV-QUAL-004).
opLast :: [FinishedOp] -> Maybe FinishedOp
opLast [] = Nothing
opLast [op] = Just op
opLast (_ : ops) = opLast ops

-- | Total init probe over an op section: explicit recursion, never
-- partial 'init' (INV-QUAL-004).
opInit :: [FinishedOp] -> Maybe [FinishedOp]
opInit [] = Nothing
opInit [_] = Just []
opInit (op : ops) = fmap (op :) (opInit ops)

checkCatchPush :: [FinishedOp] -> CatchPush -> Either String ()
checkCatchPush ops push = case ops of
  FLoadRef 1 : body
    | length body < 10 ->
        Left "catch# push section is too short to hold a prefix, a handler load and the push tail"
    | otherwise ->
        let tailOps = drop (length body - 8) body
            middle = take (length body - 8) body
        in case (opLast middle, opInit middle) of
          (Just handlerLoad, Just prefix)
            | handlerLoad /= FLoadRef (catchHandlerSlot push) ->
                Left ("catch# push must load the handler closure from slot "
                  ++ show (catchHandlerSlot push))
            | FLdcInt (catchTrampolineIdx push) `notElem` prefix ->
                Left ("catch# trampoline prefix must load infos index "
                  ++ show (catchTrampolineIdx push))
            | otherwise -> checkPushTail tailOps
          _ -> Left "catch# push must load the handler closure from its slot"
  _ -> Left "catch# push must open with aload of the fiber (slot 1)"
  where
    ok = catchOkLabel push
    checkPushTail :: [FinishedOp] -> Either String ()
    checkPushTail tailOps = case tailOps of
      FLoadRef 1 : FGetField maskOwner maskName maskDesc
        : FInvokeStatic pushOwner pushName pushDesc
        : FIfNe branch : rest
        | maskOwner /= fiber || maskName /= maskField || maskDesc /= "I" ->
            Left "catch# push must read the CURRENT mask from Fiber.mask, never a constant"
        | pushOwner /= catchFrame || pushName /= "pushCompiled"
          || pushDesc /= "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z" ->
            Left "catch# push must install via CatchFrame.pushCompiled(Fiber,Info,Object,int)Z"
        | branch /= ok ->
            Left "catch# push success branch must target the declared ok label"
        | otherwise -> case rest of
            [FLoadRef 1, FInvokeVirtual failOwner failName failDesc, FIReturn, FLabel endLabel]
              | failOwner /= fiber || failName /= "reserveFailed" || failDesc /= "()I" ->
                  Left "catch# reserve-failure branch must call Fiber.reserveFailed()I"
              | endLabel /= ok ->
                  Left "catch# push must close by falling into the declared ok label"
              | otherwise -> Right ()
            _ -> Left "catch# reserve-failure branch must be aload fiber, reserveFailed, ireturn into the ok label"
      _ -> Left "catch# push tail must read Fiber.mask then call CatchFrame.pushCompiled"

-- | Exact-shape check for a candidate pop-catch body. The four
-- @popR@ discards must arrive in compiled-layout order (pop-catch
-- @Info@, compiled catch @Info@, trampoline @Info@, handler closure),
-- each via @Fiber.popR@ (a bare @pop@ or wrong receiver refuses
-- naming the slot), then the saved mask word via @Fiber.popW@, then
-- @Abi.RETURN@ and @ireturn@. A missing unwind step refuses naming
-- the missing slot.
--
-- Parent call contract:
--
-- * Argument order and meaning: the candidate op body alone; the
--   shape is fixed, so there is nothing to configure. Pure check
--   only: it emits nothing and never mutates.
-- * Who allocates: nothing; the parent owns the pop-catch @infos@
--   index and its RETURN_POINT row (incoming = @op.resultReps@
--   lanes) and runs this check before adopting the body.
-- * Before\/after: the parent runs this check on the assembled body;
--   on @Right ()@ it installs the body under the pop-catch
--   RETURN_POINT entry, on @Left@ it reports the named error.
-- * MethodInfo rows: none; the check only constrains the body the
--   parent files under its own pop-catch row.
checkCatchPop :: [FinishedOp] -> Either String ()
checkCatchPop ops = go ops ["pop-catch Info", "compiled catch Info", "trampoline Info", "handler closure"]
  where
    go :: [FinishedOp] -> [String] -> Either String ()
    go (FLoadRef 1 : FInvokeVirtual owner name desc : FPop : rest) (what : whats)
      | owner /= fiber || name /= "popR" || desc /= "()Ljava/lang/Object;" =
          Left ("catch# pop body must discard " ++ what ++ " via Fiber.popR, never a bare pop")
      | otherwise = go rest whats
    go (FLoadRef 1 : FInvokeVirtual owner name desc : FPop2 : [FLdcInt 2, FIReturn]) []
      | owner /= fiber || name /= "popW" || desc /= "()J" =
          Left "catch# pop body must discard the saved mask word via Fiber.popW"
      | otherwise = Right ()
    go _ (what : _) =
      Left ("catch# pop body is missing the unwind of " ++ what)
    go _ [] =
      Left "catch# pop body must unwind the saved mask word then return Abi.RETURN"

-- | Exact-shape check for a candidate handler-enter tail: @aload@
-- fiber, exactly one closure load (the nullary @io@ closure; zero or
-- two-plus loads refuse as non-nullary), the exact
-- @Apply.applyVoid(Fiber,Object)I@ triple (a forged descriptor or
-- wrong receiver refuses), then @ireturn@ with nothing after.
--
-- Parent call contract:
--
-- * Argument order and meaning: the candidate op tail alone. Pure
--   check only: it emits nothing and never mutates.
-- * Who allocates: nothing; the parent owns the @io@ closure local
--   and runs this check before adopting the tail.
-- * Before\/after: the parent runs this check on the assembled tail;
--   on @Right ()@ it places the tail after the pop-catch reserve \/
--   @pushInfo@, on @Left@ it reports the named error.
-- * MethodInfo rows: none; the check only constrains the tail the
--   parent files under its own method.
checkCatchEnter :: [FinishedOp] -> Either String ()
checkCatchEnter ops = case ops of
  [FLoadRef 1, FLoadRef _, FInvokeStatic owner name desc, FIReturn]
    | owner == applyClass && name == "applyVoid"
      && desc == "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" -> Right ()
    | otherwise ->
        Left "catch# handler enter must run the closure through Apply.applyVoid(Fiber,Object)I"
  FLoadRef 1 : _ ->
    Left "catch# handler enter is nullary: exactly one closure load, applyVoid, ireturn"
  _ -> Left "catch# handler enter must open with aload of the fiber (slot 1)"

-- | Exact-shape check for a candidate @\<catch-handler\>@ trampoline
-- body against the 'CatchTrampoline' the parent intends to splice.
-- The VOID-marker reserve must open the body (BEFORE either incoming
-- register is consumed, so a reserve failure leaves @r0@\/@r1@
-- untouched) with the untouched @reserveFailed@ return; then
-- @takeR(1)@ must bank the handler local and @takeR(0)@ the
-- exception local (swapped lanes or overlapping\/receiver slots
-- refuse naming the lane); then the marker-only @voidFrame@ must be
-- pushed via @Fiber.pushInfo@ BEFORE @applyRef(Fiber, handler,
-- exception)@, whose status returns with nothing after. A consumed
-- register on the failure path, a missing VOID push or a forged
-- apply triple refuses naming the step.
--
-- Parent call contract:
--
-- * Argument order and meaning: the candidate op body first, the
--   'CatchTrampoline' it must satisfy second. Pure check only: it
--   emits nothing and never mutates.
-- * Who allocates: nothing; the parent owns both locals and the
--   void-ok label exactly as for 'catchTrampolineOps' and runs this
--   check before splicing.
-- * Before\/after: the parent runs this check on the assembled body;
--   on @Right ()@ it files the body under the @\<catch-handler\>@
--   FUNCTION row, on @Left@ it reports the named error and emits
--   nothing.
-- * MethodInfo rows: none; the check only names the row
--   'catchTrampolineOps' documents (incoming 0W2R, formal 2).
checkCatchTrampoline :: [FinishedOp] -> CatchTrampoline -> Either String ()
checkCatchTrampoline ops tramp
  | catchHandlerLocal tramp < 2 || catchExceptionLocal tramp < 2 =
      Left "catch# trampoline locals must be reference locals clear of the receiver and fiber (slot 2 or above)"
  | catchHandlerLocal tramp == catchExceptionLocal tramp =
      Left "catch# trampoline handler and exception locals must be distinct"
  | otherwise = case ops of
      FLoadRef 1 : FLdcInt 0 : FLdcInt 1
        : FInvokeVirtual reserveOwner reserveName reserveDesc
        : FIfNe vok : rest
        | (reserveOwner, reserveName, reserveDesc) /= (fiber, "reserve", "(II)Z") ->
            Left "catch# trampoline must reserve the VOID marker before consuming r0/r1"
        | vok /= catchVoidOkLabel tramp ->
            Left "catch# trampoline reserve success branch must target the declared void-ok label"
        | otherwise -> case rest of
            FLoadRef 1
              : FInvokeVirtual failOwner failName failDesc
              : FIReturn : FLabel vokAgain : body
              | (failOwner, failName, failDesc) /= (fiber, "reserveFailed", "()I") ->
                  Left "catch# trampoline reserve-failure branch must call Fiber.reserveFailed()I"
              | vokAgain /= catchVoidOkLabel tramp ->
                  Left "catch# trampoline must close the reserve failure by falling into the declared void-ok label"
              | otherwise -> checkTrampolineBody body
            _ -> Left "catch# trampoline reserve failure must be aload fiber, reserveFailed, ireturn into the void-ok label"
      _ -> Left "catch# trampoline must open by reserving the VOID marker (aload fiber, ldc 0, ldc 1, reserve)"
  where
    handler = catchHandlerLocal tramp
    exception = catchExceptionLocal tramp
    checkTrampolineBody :: [FinishedOp] -> Either String ()
    checkTrampolineBody body = case body of
      FLoadRef 1 : FLdcInt takeH
        : FInvokeVirtual takeOwnerH takeNameH takeDescH
        : FStoreRef storedH
        : FLoadRef 1 : FLdcInt takeE
        : FInvokeVirtual takeOwnerE takeNameE takeDescE
        : FStoreRef storedE : frameAndApply
        | (takeOwnerH, takeNameH, takeDescH) /= (fiber, "takeR", "(I)Ljava/lang/Object;")
          || (takeOwnerE, takeNameE, takeDescE) /= (fiber, "takeR", "(I)Ljava/lang/Object;") ->
            Left "catch# trampoline must bank r1/r0 via Fiber.takeR, never a bare register read"
        | takeH /= 1 || storedH /= handler ->
            Left "catch# trampoline must bank the handler closure from r1 into the handler local"
        | takeE /= 0 || storedE /= exception ->
            Left "catch# trampoline must bank the exception value from r0 into the exception local"
        | otherwise -> case frameAndApply of
            FLoadRef 1
              : FInvokeStatic frameOwner frameName frameDesc
              : FInvokeVirtual pushOwner pushName pushDesc
              : FLoadRef 1 : FLoadRef gotH : FLoadRef gotE
              : FInvokeStatic applyOwner applyName applyDesc
              : [FIReturn]
              | (frameOwner, frameName, frameDesc)
                /= (applyFrameClass, "voidFrame", "()Lghcjvm/rts/Info;") ->
                  Left "catch# trampoline must push the marker-only ApplyFrame.voidFrame before the lane apply"
              | (pushOwner, pushName, pushDesc)
                /= (fiber, "pushInfo", "(Lghcjvm/rts/Info;)V") ->
                  Left "catch# trampoline must install the VOID marker via Fiber.pushInfo"
              | gotH /= handler || gotE /= exception ->
                  Left "catch# trampoline must apply the handler local to the exception local"
              | (applyOwner, applyName, applyDesc)
                /= (applyClass, "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I") ->
                  Left "catch# trampoline must run the handler through Apply.applyRef(Fiber,Object,Object)I"
              | otherwise -> Right ()
            _ -> Left "catch# trampoline must push the VOID marker then applyRef with nothing after the status return"
      _ -> Left "catch# trampoline must bank the handler from r1 before the exception from r0"
