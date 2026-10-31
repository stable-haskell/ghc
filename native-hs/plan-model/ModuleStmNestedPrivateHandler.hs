-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the nested-sat @catchSTM#@ handler
-- methods.
--
-- The sibling nested-sat entry lane ('ModuleStmSatNest') mints the
-- entry method for every nested-sat @catchSTM#@ entry: it never
-- inspects the sat bodies. This module mints the three SIBLING
-- methods under the shared entry binding for the handler sat proven
-- by the shared 'ModuleStmNestedPrivate.nestedPrivateDiagnosis'
-- proof: the handler entry at @entryLabel+2@, the force resume at
-- @entryLabel+3@, and the word-result resume at @entryLabel+4@. No
-- new RTS factory, no generic call API beyond the admitted
-- @Apply.applyRef@\/@applyWord@\/@applyVoid@ transfer sequence. The
-- applied exception is never unboxed eagerly: the entry stages it and
-- ENTERs it, and only the force resume unboxes the WHNF value the
-- source case scrutinizes.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@, @-O1@
-- worker\/wrapper split):
--
-- @
-- writeProtected tv _ = let satH ds _ = case ds of
--                         I# ww -> case $wwriteHandler tv ww void# of
--                           wild1:int -> MkSolo# ww2 ->
--                             let sat = I# ww2 in MkSolo# sat
--                       in ...
-- $wwriteHandler tv ww void = case writeTVar# tv lvl void# of
--   (##) -> MkSolo# ww
-- @
--
-- * the handler sat is a lifted reentrant closure of exactly two
--   formals (the lifted exception plus one erased void), with lifted
--   result, no dead-end marker, closing over exactly the entry tv;
-- * the handler entry is a @Function@ of declared arity 2 whose
--   physical incoming lanes are the capture environment (@tv@ in
--   @r[0]@) plus the RTS-applied exception (@r[1]@): the handler
--   @Pap@ saturates through @StmCatchOps.enterHandler@ (exception via
--   @applyRef@, void via the marker-only void frame), and @Pap.enter@
--   installs capture refs ahead of applied refs;
-- * the entry reserves the two pushed Haskell-stack slots, stages the
--   tv below the force resume point, moves the exception into @r[0]@
--   and ENTERs it: the dispatcher evaluates the (possibly
--   thunk-valued) exception to WHNF and runs the force resume with
--   the forced box in @r[0]@;
-- * the force resume pops the ENTER marker, pops the staged tv,
--   unboxes the forced WHNF box (sound only after the force — a thunk
--   never reaches the checkcast), builds the worker @Pap@ through the
--   existing capture interface (empty environment — the worker closes
--   over nothing), installs the result resume point, and Pap-enters
--   the worker with the entry tv (lane order: the tv reference
--   first, the word second, the void last) through the generic
--   @Apply@ sequence;
-- * the result resume reboxes the delivered word into the
--   source-declared single-int constructor with the existing @Con.W1@
--   allocation fragment and ENTERs the fresh box, delivering the
--   lifted handler result through @r[0]@ to the awaiting
--   @CatchStmFrame@.
--
-- Lifted\/unlifted discipline: the entry binder is declared lifted
-- and the entry result rides the lifted lane. The declared handler
-- formal arity is 2 (@["lifted","void"]@, ADR0018 counts the erased
-- @VOID@ token) while the physical incoming lanes are the capture
-- environment plus the applied exception (@0W2R@). The box itself
-- never waits in a local across a safe point, and the entry never
-- checkcasts. The staged tv waits only on the Haskell stack, never
-- in a Java local across an RTS enter.
--
-- Method set: exactly three methods under the shared entry binding,
-- the entry (@b\<H\>@ with @H = E+2@, @Function@) plus the force
-- resume (@b\<F\>@ with @F = E+3@, @ReturnPoint@, one incoming ref,
-- one saved ref) plus the word-result resume (@b\<R\>@ with
-- @R = E+4@, @ReturnPoint@, one incoming word, zero saved). The
-- collection files the sibling-owned resume rows from
-- 'ModuleStmNestedPrivate.nestedHandlerResumeInfos' and joins all
-- three supplied methods under the one binding through
-- 'checkNestedPrivateHandlerJoin'.
module ModuleStmNestedPrivateHandler
  ( lowerNestedPrivateHandlerEntry
  , lowerNestedPrivateHandlerForce
  , lowerNestedPrivateHandlerResume
  , lowerNestedPrivateHandlerMethods
  , checkNestedPrivateHandlerJoin
  , proposedNestedPrivateHandlerAdmissions
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  )
import Jstg.Ast
  ( AstDoc
  , AstIdent (..)
  , Entity (ConstructorEntity)
  , astModule
  , astUnit
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleSchedSat
  ( SatCapture (SatCapture)
  , SatCaptureSite (SatCaptureSite)
  , satCaptureOps
  )
import ModuleStmNestedPrivate
  ( NestedPrivateShape (..)
  , isPlainAlt
  , loadInfo
  , nestedApplyRefTriple
  , nestedApplyVoidTriple
  , nestedApplyWordTriple
  , nestedChargeTriple
  , nestedConInitTriple
  , nestedHandlerEntryInfo
  , nestedHandlerResumeInfos
  , nestedPapDescriptorTriple
  , nestedPrivateDiagnosis
  )
import qualified ModuleStmNestedPrivate as NestedPrivate
import qualified ModuleStmAppLower as AppLower

family :: String
family = "stm catchSTM# nested private handler"

-- ------------------------------------------------------- shared gates

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c

ownerOf :: AstDoc -> String
ownerOf doc = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)

checkHashes :: ModuleRequest -> Either String ()
checkHashes req =
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left (family ++ " request lacks source and document hashes"))

checkPlacementCounts :: ModuleRequest -> RefBodyAlt -> Either String ()
checkPlacementCounts req alt =
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left (family ++ " source entry is not placed by the request inventory"))

checkLabelIndex :: RefBodyAlt -> Either String Int
checkLabelIndex alt = do
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (family ++ " source label and info index disagree"))
  Right (fromInteger (rbaLabel alt))

-- | The @infos@ index of the owned write-word worker: a function
-- placement row with a valid label and exactly the
-- word-plus-tv-plus-void source formals. The worker result lane is
-- sibling-owned (the write-word family pins the unboxed int result)
-- and never constrains the caller.
workerRowLabel :: ModuleRequest -> LM.Identity -> Either String Int
workerRowLabel req key = do
  unless (key `elem` mrInventory req)
    (Left (family ++ " worker is not covered by the request inventory"))
  case [row | row <- mrBindings req, mbId row == key] of
    [row] -> do
      unless (mbKind row == LM.KindFunction)
        (Left (family ++ " worker placement is not a function"))
      case mbLabel row of
        Just l | 0 <= l && l <= 2147483647 -> case mbArity row of
          Just 3 -> Right (fromInteger l)
          _ -> Left (family ++ " worker placement arity is not the tv-plus-word-plus-void formal triple")
        _ -> Left (family ++ " worker has no valid label")
    [] -> Left (family ++ " request has no worker placement row")
    _ -> Left (family ++ " request has duplicate worker placement rows")

-- | A qualified constructor identity from the proven rebox
-- constructor (the box constructor names a real table identity,
-- never a bare constructor name).
toConIdentity :: AstIdent -> Maybe LM.Identity
toConIdentity (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
toConIdentity _ = Nothing

-- | The request-table index of the source rebox descriptor: the
-- unique row carrying the proven box constructor identity with tag 1
-- and one @int@ field. Anything else — missing, duplicated,
-- conflicting, or misshapen — refuses before any method is minted.
reboxCtorIndex :: ModuleRequest -> NestedPrivateShape -> Either String Int
reboxCtorIndex req shape = do
  want <- case toConIdentity (npsBoxCon shape) of
    Just key -> Right key
    Nothing -> Left (family ++ " rebox constructor is not a top-level constructor identity")
  case [(index, LM.ctorTag row, LM.ctorFieldReps row)
        | (index, row) <- zip [0..] (mrConstructors req), LM.ctorId row == want] of
    [(index, 1, ["int"])] | index <= 2147483647 -> Right index
    [(_, _, _)] -> Left (family ++ " request rebox descriptor disagrees with the source layout")
    [] -> Left (family ++ " request lacks the source rebox descriptor")
    _ -> Left (family ++ " request rebox descriptor is ambiguous")

-- ------------------------------------------------- request prelude

-- | The re-derived source proof with all request placement metadata:
-- the shared nested private shape, the handler entry, force and
-- result labels, the worker @infos@ index and the rebox
-- constructor-table index. Every lowering entry point runs this
-- prelude, so a forged alternative refuses before any method is
-- minted.
handlerPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (NestedPrivateShape, Int, Int, Int, Int, Int, Int)
handlerPrelude doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " application alternative is not a plain body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- nestedPrivateDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let handler = label + 2
      force = label + 3
      result = label + 4
  unless (toInteger result <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  formals <- AppLower.entryClosureFormals family doc (rbaIdent alt)
  let spells = map AppLower.formalSpell formals
  unless (rbaKind alt == Function && rbaArity alt == 2
      && rbaArgSpells alt == spells && spells == ["unlifted", "void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == []
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == npsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkHandlerEntry alt spells entryRow
  workerLabel <- workerRowLabel req (npsHandlerWorkerKey shape)
  unless (workerLabel /= handler && workerLabel /= force && workerLabel /= result)
    (Left (family ++ " worker label collides with the handler private placement"))
  ctorIndex <- reboxCtorIndex req shape
  Right (shape, label, handler, force, result, workerLabel, ctorIndex)
  where
    checkHandlerEntry alt_ spells_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 2 && mbArgReps row == Just spells_
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == spells_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by the force method: 0 module, 1 fiber, 2-3
-- the unwrapped int word (a JVM long occupies two locals), 4-6 the
-- @Pap@ env scratch arrays, 7 the worker @Pap@, 8 the staged tv. The
-- staged tv waits only for the worker @Pap@ construction and the two
-- lane applies: no RTS enter runs while it sits in the local.
wordSlot, wordsSlot, refsSlot, tagsSlot, actionSlot, tvSlot :: Int
wordSlot = 2
wordsSlot = 4
refsSlot = 5
tagsSlot = 6
actionSlot = 7
tvSlot = 8

-- | Slot plan, shared by the result resume method: 2 the unboxed
-- result int staged from @w[0]@, 4 the allocated box. The box itself
-- never waits in a local across a safe point.
resumeWordSlot, resumeBoxSlot :: Int
resumeWordSlot = 2
resumeBoxSlot = 4

-- | One Haskell reference-bank read: @Fiber.r[n]@.
bankRef :: Int -> [FinishedOp]
bankRef n =
  [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt n, FArrayLoad
  ]

-- | The ENTER transfer status: enter the staged @r[0]@ closure and
-- run the pushed resume when its evaluation completes (@Abi.ENTER@).
enterStatus :: [FinishedOp]
enterStatus = [FLdcInt 1, FIReturn]

-- | Pop the frame's own return slot, discarded: the resume-role head
-- every force resume opens with (the ENTER dispatch pushes the marker
-- the resume must pop before reading its incoming value).
popFrameHead :: [FinishedOp]
popFrameHead =
  [ FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  ]

-- | Push one resume @Info@ from the owned @infos@ window: the exact
-- explicit-stack install. The atomic reserve covering the pushed slot
-- runs at the resume head ahead of this window.
pushResume :: String -> Int -> [FinishedOp]
pushResume owner idx =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  ]

-- | Lower the handler entry method @b\<H\>@: the explicit reserve for
-- the two pushed Haskell-stack slots (the staged tv plus the force
-- resume point), the tv staged below the force resume install, the
-- applied exception moved into @r[0]@, and the ENTER transfer into
-- it. The tv stage loads the fiber twice: once as the @pushR@
-- receiver and once for the bank read of the staged value. The tv
-- is never checkcast here (it is already a @TVar@ cell the capture
-- installed); the exception is never checkcast here (it may be a
-- thunk, and only the force resume unboxes the WHNF value the
-- source case scrutinizes). No continuation runs here: the
-- dispatcher evaluates the staged closure and runs the force resume
-- with the forced box in @r[0]@.
lowerNestedPrivateHandlerEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerNestedPrivateHandlerEntry doc req alt = do
  (shape, label, handler, force, _, _, _) <- handlerPrelude doc req alt
  let owner = ownerOf doc
      resLabel = "b" ++ show handler ++ "res"
  info <- case nestedHandlerEntryInfo (npsHandlerCapture shape) (toInteger label) of
    Right proven -> Right proven
    Left why -> Left (family ++ " handler row disagrees with source: " ++ why)
  let code = [FLabel ("b" ++ show handler)]
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 2
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
           , FIfNe resLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel resLabel
           ]
        ++ [ FLoadRef 1
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
           ]
        ++ pushResume owner force
        ++ [ FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 1
           , FArrayLoad
           , FArrayStore
           ]
        ++ enterStatus
  Right (FinishedMethod
    (npsEntry shape)
    owner
    ("b" ++ show handler) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)

-- | Lower the force resume @b\<F\>@: reserve the result install,
-- discard the ENTER marker, pop the staged tv, unbox the forced WHNF
-- box (sound only after the entry ENTERs it — a thunk never reaches
-- the checkcast), build the worker @Pap@ through the existing capture
-- interface (empty environment — the worker closes over nothing),
-- install the result resume point on the Haskell stack, and Pap-enter
-- the worker with the entry tv then the unwrapped word then the void
-- token through the generic @Apply@ sequence (the tv stages the
-- larger @Pap@ in @r[0]@; the word stages it again; the void transfer
-- enters it). Each prefix apply (ref, word) carries the
-- 'guardApply' window, so only the expected @RETURN@ (2) continues
-- and any other status returns untouched; the final void transfer
-- returns its status directly. Reserve budget @(0,1)@: the single
-- pushed resume @Info@, no pushed words or refs.

-- | Guard one prefix @Apply@ status: @DUP@ the status, subtract the
-- expected @RETURN@ (2), return the untouched status when the
-- difference is nonzero, and @POP@ the tested copy only on the
-- expected path. The source @Pap@ arity proof guarantees no
-- saturation on these prefixes, so only status 2 continues.
guardApply :: String -> [FinishedOp]
guardApply ok =
  [ FDup
  , FLdcInt (-2)
  , FIAdd
  , FIfEq ok
  , FIReturn
  , FLabel ok
  , FPop
  ]
lowerNestedPrivateHandlerForce :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerNestedPrivateHandlerForce doc req alt = do
  (shape, label, _, force, result, workerLabel, _) <- handlerPrelude doc req alt
  let owner = ownerOf doc
      okLabel = "b" ++ show force ++ "ok"
      refOk = "b" ++ show force ++ "g1"
      wordOk = "b" ++ show force ++ "g2"
  info <- case nestedHandlerResumeInfos (toInteger label) of
    [forceInfo, _] -> Right forceInfo
    _ -> Left (family ++ " handler resume rows disagree with the private family")
  let (descOwner, descName, descDesc) = nestedPapDescriptorTriple
      site = SatCaptureSite
        (loadInfo owner workerLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic descOwner descName descDesc
             ])
        (loadInfo owner workerLabel)
        wordsSlot refsSlot tagsSlot actionSlot 9
  captureOps <- case satCaptureOps (SatCapture (npsHandlerWorker shape) [] [] 3) [] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " worker capture disagrees with source: " ++ why)
  let (refOwner, refName, refDesc) = nestedApplyRefTriple
      (wordOwner, wordName, wordDesc) = nestedApplyWordTriple
      (voidOwner, voidName, voidDesc) = nestedApplyVoidTriple
      code = [FLabel ("b" ++ show force)]
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           ]
        ++ popFrameHead
        ++ [ FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FStoreRef tvSlot
           ]
        ++ bankRef 0
        ++ [ FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
           , FStoreWord wordSlot
           ]
        ++ captureOps
        ++ [ FLoadRef 1
           ]
        ++ loadInfo owner result
        ++ [ FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1, FLoadRef actionSlot, FLoadRef tvSlot
           , FInvokeStatic refOwner refName refDesc
           ]
        ++ guardApply refOk
        ++ [ FLoadRef 1
           ]
        ++ bankRef 0
        ++ [ FLoadWord wordSlot
           , FInvokeStatic wordOwner wordName wordDesc
           ]
        ++ guardApply wordOk
        ++ [ FLoadRef 1
           ]
        ++ bankRef 0
        ++ [ FInvokeStatic voidOwner voidName voidDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (npsEntry shape)
    owner
    ("b" ++ show force) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 9 [info] code)

-- | Lower the result resume @b\<R\>@: discard the return point,
-- stage the worker's unboxed int from @w[0]@, allocate the
-- source-proven rebox cell with the exact 16-byte charge after
-- success, root it in @Fiber.r[0]@ as the @MkSolo#@ terminal value,
-- and return the ENTER status (the dispatcher enters the fresh box,
-- which is already WHNF, and runs the awaiting @CatchStmFrame@ with
-- the lifted handler result in @r[0]@). Reserve budget @(0,0)@: no
-- pushed saves, and the resume pushes nothing. The resume never
-- casts: the staged value is the worker's delivered word, never a
-- lifted box.
lowerNestedPrivateHandlerResume :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerNestedPrivateHandlerResume doc req alt = do
  (shape, label, _, _, result, _, ctorIndex) <- handlerPrelude doc req alt
  let owner = ownerOf doc
      okLabel = "b" ++ show result ++ "ok"
  info <- case nestedHandlerResumeInfos (toInteger label) of
    [_, resultInfo] -> Right resultInfo
    _ -> Left (family ++ " handler resume rows disagree with the private family")
  let (conOwner, conInit, conDesc) = nestedConInitTriple
      (chargeOwner, chargeName, chargeDesc) = nestedChargeTriple
      code = [FLabel ("b" ++ show result)]
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 0
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FPop
           , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0, FArrayLoadLong
           , FStoreWord resumeWordSlot
           , FNew "ghcjvm.rts.Con$W1", FDup
           , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
           , FLdcInt ctorIndex, FArrayLoad
           , FLoadWord resumeWordSlot
           , FInvokeSpecial conOwner conInit conDesc
           , FLoadRef 1, FLdcLong 16
           , FInvokeStatic chargeOwner chargeName chargeDesc
           , FStoreRef resumeBoxSlot
           , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0, FLoadRef resumeBoxSlot, FArrayStore
           , FLdcInt 1
           , FIReturn
           ]
  Right (FinishedMethod
    (npsEntry shape)
    owner
    ("b" ++ show result) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 5 [info] code)

-- | Lower the whole handler spine: the entry method plus the force
-- resume plus the word-result resume, in label order, under the
-- shared entry binding.
lowerNestedPrivateHandlerMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerNestedPrivateHandlerMethods doc req alt = do
  entry <- lowerNestedPrivateHandlerEntry doc req alt
  force <- lowerNestedPrivateHandlerForce doc req alt
  resume <- lowerNestedPrivateHandlerResume doc req alt
  Right [entry, force, resume]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkNestedPrivateHandlerJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkNestedPrivateHandlerJoin doc req alt supplied = do
  fresh <- lowerNestedPrivateHandlerMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))

-- | The proposed STM admissions this lane emits: none. The entry
-- enters a pure worker through the already-admitted generic word and
-- void transfers, and the resume allocates through the request
-- constructor table, so the validator needs no new admission. The
-- entry passes the generic reserve-before-push entry role (explicit
-- reserve plus the force pushInfo, no pops) and the force resume
-- passes the generic entry-plus-resume role (explicit
-- @reserveCurrentSegment@ before the first push, the ENTER-marker
-- pop, the admitted ref-word-void @Apply@ triple with each prefix
-- status guarded to @RETURN@ (2) via the @DUP@\/@IADD@\/@IFEQ@
-- window) and the result resume passes the generic
-- pop\/no-cast word-resume window exactly like the sibling word-call
-- resume (Root review confirms these windows against
-- 'FinishedMethod.checkFrameDiscipline').
proposedNestedPrivateHandlerAdmissions :: [(String, String, String)]
proposedNestedPrivateHandlerAdmissions = NestedPrivate.proposedNestedPrivateAdmissions
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

The handler spine carries no new runtime triple
(@Apply.applyRef@, @Apply.applyWord@, @Apply.applyVoid@,
@Pap.descriptor@\/@Pap@ init, @Con$W1@ init,
@AllocationCharge.chargeAfterSuccess@ are all admitted), so the
validator needs no new admission.

1. Produce: the nested-sat placement owns FIVE contiguous labels
(the entry plus the child action, the handler entry, the handler
force and the handler word-result resumes). The guard stays the
single nested-sat guard; the parent extends the label pin from three
to five. The binding and the body alternative are unchanged (refs
stay @[]@: both workers resolve through the request inventory plus
their placement rows, never as entry operands).

2. Collection (native-hs\/plan-model\/ModuleCollection.hs): no
expected-list change is needed for the plain nested alt (the resume
claims ride the filed private rows, not @bodyAltResumes@). The filed
rows are the entry info plus 'stmSatNestPrivateMethodInfos' (now the
child, handler-entry, force and result rows). The three handler
methods join under the one binding through
'checkNestedPrivateHandlerJoin' (beside the child join gate):

    joinNestedPrivateHandler (ident, _, _, _) =
      case [m | m <- methods, fmBinding m == ident] of
        slice@[_, _, _, _, _] -> case checkNestedPrivateHandlerJoin doc req alt (drop 2 slice) of
          Right () -> Right ()
          Left why -> Left ("library STM nested-sat handler join contradicts its source shape: " ++ why)
        _ -> Left ("library STM nested-sat binding without exactly five joined methods: "
          ++ LM.prettyIdentity ident)

3. Envelope (native-hs\/plan-model\/ModuleEnvelope.hs; import
ModuleStmNestedPrivateHandler
(lowerNestedPrivateHandlerMethods, checkNestedPrivateHandlerJoin)):
the handler lane guard (beside the nested-sat child lane) lowers the
triple through 'lowerNestedPrivateHandlerMethods' in both the library
lane and the assembly re-derivation lane, and joins through
'checkNestedPrivateHandlerJoin' in 'joinNestedPrivateHandler'.

4. Makefile (beside native-stm-sat-nest-check-build): an exact -i
closure build of
native-hs\/plan-model\/ModuleStmNestedPrivateHandlerCheck.hs with its
own owned obj\/dumps (pure legs, no tools needed):

    .PHONY: native-stm-nested-private-handler-check-build
    .NOTPARALLEL: native-stm-nested-private-handler-check-build
    native-stm-nested-private-handler-check-build: ## Strict nested private handler checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
    	@set -eu; \
    	OUTDIR="$(BUILD_ROOT)/native-cli/stm-nested-private-handler-check-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-nested-private-handler-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
    	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
    	  -package base \
    	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
    	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-nested-private-handler-check \
    	  -main-is Main \
    	  native-hs/plan-model/ModuleStmNestedPrivateHandlerCheck.hs \
    	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-nested-private-handler-check"
-}
