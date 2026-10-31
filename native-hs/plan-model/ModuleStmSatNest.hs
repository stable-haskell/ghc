-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Nested-sat @catchSTM#@ lowering for the production
-- @writeProtected@ geometry: an entry whose body is a spine of two
-- nested non-recursive sat lets ending in the @catchSTM#@ primop
-- application, where the child operand is an action-form sat (one
-- erased void formal) and the handler operand is a sat (the handler
-- form takes the lifted exception formal plus one erased void
-- formal).
--
-- SOURCE ONLY for shapes; the lowering mints complete methods
-- through the EXISTING native scheduling\/case\/capture machinery
-- ('ModuleSchedSat' capture planning plus the @Pap@ descriptor and
-- cloning constructor, the existing @FinishedOp@ vocabulary). It
-- performs no producer\/collection\/envelope\/validator edits (see
-- the seam proposal below, which the parent applies), never invents
-- RTS APIs, and never weakens an existing refusal.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@) and the
-- admitted production capture:
--
-- @
-- writeProtected tv _ = let sat0 ds _ = case ds of ... in
--                       let sat2 _ = childWorker tv void# in
--                       catchSTM# sat2 sat0 void#
-- @
--
-- * the outer let binds the handler sat (two formals: the lifted
--   exception plus one erased void) whose body is a case tree over
--   the exception ending in a constructor, transitively applying an
--   owned worker;
-- * the inner let rebinds the same sat name to the child-action sat
--   (one erased void formal) whose body applies the owned child
--   worker to the captured entry formals;
-- * the final body is the @catchSTM#@ primop application reading
--   @[child, handler, void#]@;
-- * no sat is dead: every flattened sat flows into the primop
--   operands, and the child is always the action form.
--
-- Single-sat entries stay with the sibling sat lane: this lane
-- admits exactly two sats and refuses anything else, so the two
-- lanes are disjoint by construction.
--
-- Explicit-stack discipline: no Haskell value waits out an RTS enter
-- call in a Java local. The entry method binds each free entry
-- formal once from its source bank lane, materializes the child
-- @Pap@ (through the existing 'satCaptureOps' cloning constructor
-- with arity one) and the handler @Pap@ (same constructor with the
-- source formal count as arity), installs the resume point, pushes
-- the @CatchStmFrame@, and enters the child action. The sat action
-- methods under the two private FUNCTION rows stay sibling-owned
-- (existing REF tail lowering over each sat body), exactly like the
-- single-sat lane.
--
-- Logical-VOID-arity\/physical-bank discipline (ADR0018): the
-- declared formal arity is the source formal count while the erased
-- void formals ride no bank; word-lane frees ride @Fiber.w@ and
-- reference-lane frees ride @Fiber.r@.
--
-- Method set: the entry method alone (@b\<E\>@, @Function@). The
-- four sibling-owned private rows (@E+1@ child action @Function@,
-- @E+2@ handler entry @Function@, @E+3@ handler force @ReturnPoint@,
-- @E+4@ handler word-result @ReturnPoint@) are sibling-placed
-- through 'stmSatNestPrivateMethodInfos' (row constructors shared
-- with 'ModuleStmNestedPrivate'); the entry only reads those
-- module-table slots through its @loadInfo@ prefixes and must not
-- double-file the rows in its own infos, or the module uniqueness
-- gate trips once the sibling methods land.
module ModuleStmSatNest
  ( satNestShape
  , satNestFacts
  , satNestDiagnosis
  , satNestOperandRefs
  , proposedStmSatNestAdmissions
  , stmSatNestPrivateMethodInfos
  , lowerCatchStmSatNestMethod
  , checkStmSatNestJoin
  ) where

import Control.Monad (unless)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstBind (..)
  , AstBinder
  , AstDoc
  , AstIdent
  , AstRep (..)
  , AstRhs (..)
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleSchedSat
  ( SatCapture (..)
  , SatCaptureSite (..)
  , captureSlotEnv
  , satCaptureOps
  , satCapturePlan
  )
import ModuleStmNestedPrivate
  ( nestedChildInfo
  , nestedHandlerEntryInfo
  , nestedHandlerResumeInfos
  )
import ModuleSchedSeq (SchedSat (..))
import ModuleStmApp
  ( CatchSatForm (..)
  , CatchStmAppShape (..)
  , catchStmAppDiagnosis
  , catchStmNestedSats
  )
import qualified ModuleStmAppLower as AppLower

family :: String
family = "stm catchSTM# nested sat"

-- ------------------------------------------------------- source gates

-- | The wanted identity names a top-level value of this document.
inModule :: AstDoc -> LM.Identity -> Bool
inModule doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && LM.identModule wanted == astModule doc
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | Only the plain constructor carries an application tail. The case,
-- let, lexical, algebraic and lifecycle constructors carry resumes or
-- private infos this lowering never reads; they refuse here.
isPlainAlt :: RefBodyAlt -> Bool
isPlainAlt RefBodyAlt{} = True
isPlainAlt _ = False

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
  unless (rbaLabel alt >= 0 && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (family ++ " source label and info index disagree"))
  Right (fromInteger (rbaLabel alt))

-- | First index of an element in a list, 'Nothing' when absent.
nestIndex :: Eq a => a -> [a] -> Maybe Int
nestIndex target xs = go 0 xs
  where
    go _ [] = Nothing
    go n (y : ys)
      | target == y = Just n
      | otherwise = go (n + 1) ys

-- ------------------------------------------------- spine shape proof

-- | Recognize a nested-sat @catchSTM#@ entry by its full inventory
-- identity. Generated names play no role.
satNestShape :: AstDoc -> LM.Identity -> Bool
satNestShape doc wanted =
  either (const False) (const True) (satNestDiagnosis doc wanted)

-- | Total recognition over 'satNestDiagnosis'.
satNestFacts :: AstDoc -> LM.Identity -> Maybe CatchStmAppShape
satNestFacts doc wanted =
  either (const Nothing) Just (satNestDiagnosis doc wanted)

-- | Diagnose one identity against the nested-sat family: the shared
-- 'catchStmAppDiagnosis' proof plus the nested-lane gates — exactly
-- two flattened sats, the child an action-form sat, and no sat left
-- outside the primop operands (a sat the primop never reads is dead
-- code, never a second child). The single-sat lane stays disjoint:
-- one sat refuses here and belongs there.
satNestDiagnosis :: AstDoc -> LM.Identity -> Either String CatchStmAppShape
satNestDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " entry identity is outside the source module inventory"))
  shape <- catchStmAppDiagnosis doc wanted
  unless (length (csaSats shape) == 2)
    (Left (family ++ " family does not bind exactly two sats"))
  quads <- catchStmNestedSats doc wanted
  let forms = [(ident, form) | (ident, _, form, _) <- quads]
  childForm <- case lookup (csaChild shape) forms of
    Just form -> Right form
    Nothing -> Left (family ++ " nested sat child is not a flattened sat")
  unless (childForm == CatchSatAction)
    (Left (family ++ " nested sat child is not a sat action"))
  unless (all (`elem` [csaChild shape, csaHandler shape]) (csaSats shape))
    (Left (family ++ " family leaves a sat outside the primop operands"))
  Right shape

-- | The operand references the producer covers: none. Both frame
-- operands are capture-materialized sat @Pap@ values (locals under
-- the sibling-placed private rows), so no entry-time owned @Pap@
-- exists to cover; the sat bodies' owned workers resolve under the
-- sibling-owned action methods.
satNestOperandRefs :: CatchStmAppShape -> Maybe [LM.Identity]
satNestOperandRefs _ = Just []

-- | One flattened sat binding by its primop operand identity. The
-- identities come from the proven shape, so absence is an internal
-- disagreement, never a source deviation.
findQuad :: AstIdent -> [(AstIdent, [AstIdent], CatchSatForm, AstBind)]
  -> Either String (AstIdent, [AstIdent], CatchSatForm, AstBind)
findQuad ident quads = case [quad | quad@(qident, _, _, _) <- quads, qident == ident] of
  [quad] -> Right quad
  [] -> Left (family ++ " nested sat operand is not a flattened sat")
  _ -> Left (family ++ " nested sat operand is ambiguous in the flattened spine")

-- | Plan one sat capture: re-read the source closure formals from
-- the flattened binding (never guessed from the shape alone) and
-- check the formal count against the proven form — one erased void
-- for the action form, the exception plus one erased void for the
-- handler form. The returned capture rides the existing
-- 'satCapturePlan' lanes; its @arityLeft@ is the source formal
-- count, so the handler @Pap@ stays a two-argument closure.
planSatCapture :: [AstBinder] -> (AstIdent, [AstIdent], CatchSatForm, AstBind)
  -> Either String (AstIdent, SatCapture)
planSatCapture formals (ident, captures, form, AstBind _ rhs) = case rhs of
  AstClosure _ _ _ satArgs _ _ _ -> do
    voidFormal <- case (form, satArgs) of
      (CatchSatAction, [one])
        | null (binderReps one) -> Right one
        | otherwise -> Left (family ++ " nested sat child does not take exactly one erased void formal")
      (CatchSatHandler, [_, void])
        | null (binderReps void) -> Right void
        | otherwise -> Left (family ++ " nested sat handler does not take the exception formal plus one erased void formal")
      _ -> Left (family ++ " nested sat formal count disagrees with its proven form")
    capture <- case satCapturePlan formals (SchedSat ident captures voidFormal) of
      Right planned -> Right planned
      Left why -> Left (family ++ " nested sat capture disagrees with source: " ++ why)
    Right (ident, capture { satArityLeft = length satArgs })
  AstConRhs _ _ _ _ -> Left (family ++ " nested sat binding is not a closure")

-- ------------------------------------------------------- RTS triples

-- | The exact runtime triples this lowering emits. The two frame
-- triples are a subset of the sibling
-- 'ModuleStmAppLower.proposedStmAppAdmissions' values, pinned here
-- byte-for-byte; the @Pap@ descriptor and cloning-constructor
-- windows are exactly the scheduling sat-capture windows the
-- single-sat lane already emits, so no further triple is proposed.
--
-- @CatchStmFrame.push@: atomic @(1,4)@ reserve, begins the child
-- transaction, caller enters the action.
catchStmPushTriple :: (String, String, String)
catchStmPushTriple =
  ("ghcjvm.rts.CatchStmFrame", "push"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")

-- | @Stm.enterNullaryAction@: void-step entry of the child @Pap@
-- through @Apply.applyVoid@.
enterNullaryTriple :: (String, String, String)
enterNullaryTriple =
  ("ghcjvm.rts.Stm", "enterNullaryAction"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The two proposed STM admissions this spine emits (a subset of
-- the sibling 'ModuleStmAppLower.proposedStmAppAdmissions' values,
-- pinned here byte-for-byte).
proposedStmSatNestAdmissions :: [(String, String, String)]
proposedStmSatNestAdmissions =
  [ catchStmPushTriple
  , enterNullaryTriple
  ]

-- ------------------------------------------------- lowering prelude

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry label, the entry formals, both planned sat
-- captures with their capture-site slot windows, the shared free
-- environment and the enclosing method bound. Every lowering entry
-- point runs this prelude, so a forged alternative refuses before
-- any method is minted.
data SatNestPlan = SatNestPlan
  { snpShape :: CatchStmAppShape
  , snpLabel :: Int
  , snpFormals :: [AstBinder]
  , snpChildCapture :: SatCapture
  , snpChildSite :: (Int, Int, Int, Int)
  , snpHandlerCapture :: SatCapture
  , snpHandlerSite :: (Int, Int, Int, Int)
  , snpSlotEnv :: [(AstIdent, Int)]
  , snpMaxLocals :: Int
  }

satNestPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String SatNestPlan
satNestPrelude doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " nested sat application alternative is not a plain body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- satNestDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  formals <- AppLower.entryClosureFormals family doc (rbaIdent alt)
  let spells = map AppLower.formalSpell formals
  unless (rbaKind alt == Function && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == []
      && null (rbaCaptures alt))
    (Left (family ++ " nested sat body alternative disagrees with the source contract"))
  quads <- catchStmNestedSats doc (rbaIdent alt)
  childQuad <- findQuad (csaChild shape) quads
  handlerQuad <- findQuad (csaHandler shape) quads
  (_, childCapture) <- planSatCapture formals childQuad
  (_, handlerCapture) <- planSatCapture formals handlerQuad
  let unionW = nub (satFreeW childCapture ++ satFreeW handlerCapture)
      unionR = nub (satFreeR childCapture ++ satFreeR handlerCapture)
      -- Width-correct capture env shared with the single-sat lane
      -- ('captureSlotEnv'): words stride by two, refs follow.
      (slotEnv, nEnv) = captureSlotEnv unionW unionR
      childSite = (nEnv + 2, nEnv + 3, nEnv + 4, nEnv + 5)
      handlerSite = (nEnv + 6, nEnv + 7, nEnv + 8, nEnv + 9)
      maxLocals = nEnv + 10
  unless (maxLocals <= 64)
    (Left (family ++ " nested sat capture exceeds the bounded slot count"))
  unless (toInteger label + 2 <= 2147483647)
    (Left (family ++ " nested sat placement exceeds Info-index bounds"))
  entryRow <- case [row | row <- mrBindings req, mbId row == csaEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkSatNestEntry spells alt entryRow shape
  Right (SatNestPlan shape label formals childCapture childSite
    handlerCapture handlerSite slotEnv maxLocals)
  where
    checkSatNestEntry :: [String] -> RefBodyAlt -> ModuleBinding -> CatchStmAppShape -> Either String ()
    checkSatNestEntry spells_ alt_ row _shape = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length spells_)) && mbArgReps row == Just spells_
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [] && mbBody row == Nothing)
        (Left (family ++ " nested sat binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == spells_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " nested sat body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " nested sat binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | The module-table @infos@ load window for one label.
loadInfo :: String -> Int -> [FinishedOp]
loadInfo owner idx =
  [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx, FArrayLoad
  ]

-- | Bind one word-lane free formal from the @w@ bank into its capture
-- env slot.
bindNestWordOp :: [AstIdent] -> [(AstIdent, Int)] -> AstIdent -> Either String [FinishedOp]
bindNestWordOp bank slotEnv ident = do
  slot <- case lookup ident slotEnv of
    Just s -> Right s
    Nothing -> Left (family ++ " nested sat free variable has no capture slot")
  idx <- case nestIndex ident bank of
    Just i -> Right i
    Nothing -> Left (family ++ " nested sat word free has no source bank lane")
  Right [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt idx, FArrayLoadLong, FStoreWord slot]

-- | Bind one reference-lane free formal from the @r@ bank into its
-- capture env slot.
bindNestRefOp :: [AstIdent] -> [(AstIdent, Int)] -> AstIdent -> Either String [FinishedOp]
bindNestRefOp bank slotEnv ident = do
  slot <- case lookup ident slotEnv of
    Just s -> Right s
    Nothing -> Left (family ++ " nested sat free variable has no capture slot")
  idx <- case nestIndex ident bank of
    Just i -> Right i
    Nothing -> Left (family ++ " nested sat ref free has no source bank lane")
  Right [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt idx, FArrayLoad, FStoreRef slot]

-- | Lower one nested-sat @catchSTM#@ application through the exact
-- frame role: bind each free formal once from the bank into the
-- shared capture env, materialize the child @Pap@ (arity one)
-- through the EXISTING capture interface, materialize the handler
-- @Pap@ (source formal count as arity) through the same interface,
-- install the exact @CatchStmFrame.push@ (atomic @(1,4)@ reserve
-- inside) through the boolean failure branch (untouched
-- @reserveFailed@ return), then the @Stm.enterNullaryAction@ entry
-- of the SAME child @Pap@ plus the status return. Exactly two sats
-- with the child in action form and no dead sat: anything else
-- refuses with a precise message. The two private FUNCTION rows
-- live at @entryLabel+1@ (child) and @entryLabel+2@ (handler),
-- sibling-placed; the sat action methods under them stay
-- sibling-owned. No raw pushes, no pops, no name-based bypass: both
-- frame operands are source-bound @Pap@ values.
lowerCatchStmSatNestMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmSatNestMethod doc req alt = do
  plan <- satNestPrelude doc req alt
  let shape = snpShape plan
      label = snpLabel plan
      formals = snpFormals plan
      slotEnv = snpSlotEnv plan
      maxLocals = snpMaxLocals plan
      owner = ownerOf doc
      okLabel = "b" ++ show label ++ "ok"
      unionW = nub (satFreeW (snpChildCapture plan) ++ satFreeW (snpHandlerCapture plan))
      unionR = nub (satFreeR (snpChildCapture plan) ++ satFreeR (snpHandlerCapture plan))
      formalBankW = [binderIdent b | b <- formals, binderReps b == [AstRep "int"]]
      formalBankR = [binderIdent b | b <- formals, not (null (binderReps b)), binderReps b /= [AstRep "int"]]
  wordBinds <- mapM (bindNestWordOp formalBankW slotEnv) unionW
  refBinds <- mapM (bindNestRefOp formalBankR slotEnv) unionR
  let (childWords, childRefs, childTags, childAction) = snpChildSite plan
      (handlerWords, handlerRefs, handlerTags, handlerAction) = snpHandlerSite plan
      siteFor (wordsSlot, refsSlot, tagsSlot, actionSlot) idx = SatCaptureSite
        (loadInfo owner idx
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo owner idx)
        wordsSlot refsSlot tagsSlot actionSlot maxLocals
  childOps <- case satCaptureOps (snpChildCapture plan) slotEnv (siteFor (childWords, childRefs, childTags, childAction) (label + 1)) of
    Right ops -> Right ops
    Left why -> Left (family ++ " nested sat child capture disagrees with source: " ++ why)
  handlerOps <- case satCaptureOps (snpHandlerCapture plan) slotEnv (siteFor (handlerWords, handlerRefs, handlerTags, handlerAction) (label + 2)) of
    Right ops -> Right ops
    Left why -> Left (family ++ " nested sat handler capture disagrees with source: " ++ why)
  let (pushOwner, pushName, pushDesc) = catchStmPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
      code = [FLabel ("b" ++ show label)]
        ++ concat wordBinds ++ concat refBinds ++ childOps ++ handlerOps
        ++ [ FLoadRef 1, FLoadRef childAction, FLoadRef handlerAction
           , FInvokeStatic pushOwner pushName pushDesc
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1, FLoadRef childAction
           , FInvokeStatic enterOwner enterName enterDesc
           , FIReturn
           ]
      wordIns = length [() | b <- formals, binderReps b == [AstRep "int"]]
      refIns = length [() | b <- formals, not (null (binderReps b)), binderReps b /= [AstRep "int"]]
      entryInfo = MethodInfo label Function ("b" ++ show label) (length formals) wordIns refIns 0 0 False
  Right (FinishedMethod
    (csaEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) maxLocals [entryInfo] code)

-- | The four sibling-owned private rows at request @entryLabel+1@
-- (child action) through @entryLabel+4@ (handler word-result
-- resume): the child @Function@ row and the handler entry @Function@
-- row, derived from the same capture plan as the entry lowering
-- through the shared 'ModuleStmNestedPrivate' row constructors, plus
-- the handler force and word-result @ReturnPoint@ rows. The formal
-- arity is the source formal count (one for the action-form child,
-- two for the proven handler form); the handler entry additionally
-- counts the applied exception the RTS delivers through the
-- saturated handler @Pap@ (@Pap.enter@ installs capture refs ahead
-- of applied refs, so the entry reads one more incoming ref than the
-- capture environment holds). The call refuses unless the identity
-- proves the nested-sat shape. The sibling private lanes own these
-- rows; the entry must not double-file them (its own infos carry
-- only the entry row, or the module uniqueness gate trips).
stmSatNestPrivateMethodInfos :: AstDoc -> LM.Identity -> Integer -> Either String [MethodInfo]
stmSatNestPrivateMethodInfos doc wanted entryLabel = do
  shape <- satNestDiagnosis doc wanted
  quads <- catchStmNestedSats doc wanted
  formals <- AppLower.entryClosureFormals family doc wanted
  childQuad <- findQuad (csaChild shape) quads
  handlerQuad <- findQuad (csaHandler shape) quads
  (_, childCapture) <- planSatCapture formals childQuad
  (_, handlerCapture) <- planSatCapture formals handlerQuad
  unless (entryLabel + 4 <= 2147483647)
    (Left (family ++ " nested sat private placement exceeds Info-index bounds"))
  unless (satArityLeft childCapture == 1)
    (Left (family ++ " nested sat child arity disagrees with its action form"))
  unless (satArityLeft handlerCapture == 2)
    (Left (family ++ " nested sat handler arity disagrees with its proven form"))
  childInfo <- case nestedChildInfo childCapture entryLabel of
    Right proven -> Right proven
    Left why -> Left (family ++ " nested sat child row disagrees with source: " ++ why)
  handlerInfo <- case nestedHandlerEntryInfo handlerCapture entryLabel of
    Right proven -> Right proven
    Left why -> Left (family ++ " nested sat handler row disagrees with source: " ++ why)
  Right ([childInfo, handlerInfo] ++ nestedHandlerResumeInfos entryLabel)

-- | Assembly re-derivation: re-lower the bound entry through the
-- nested-sat lowering and demand exact method equality, so a
-- caller-supplied method can never slip in uncompared.
checkStmSatNestJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmSatNestJoin doc req alt supplied = do
  fresh <- lowerCatchStmSatNestMethod doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied method disagrees with the re-derived method"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan-model\/ModuleProduce.hs, guard
chain beside the stmRetryShape line; import ModuleStmSatNest
(satNestShape, satNestFacts, satNestOperandRefs)):

      else if satNestShape doc ident then assembleSatNestAlt ident entryGlobal blockGlobals

   Assembler (beside assembleEntrySeqAlt; placement owns five
   contiguous labels: the entry plus the child action, the handler
   entry, the handler force and the handler word-result resumes):

    assembleSatNestAlt ident_ label labels = do
      unless (labels == [label, label + 1, label + 2, label + 3, label + 4]) (Left "STM nested-sat placement needs the entry plus its four private labels")
      shape <- case satNestFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM nested-sat placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case satNestOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM nested-sat operands are not top-level values: " ++ LM.identityKey ident_)
      let binding = ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") ["unlifted", "void"] [] Nothing))
          alt = RefBodyAlt ident_ label Function 2 (fromInteger label) operandRefs [] ["unlifted", "void"] ["lifted"]
      pure (ident_, binding, Nothing, Just alt)

   The guard must sit beside the sat-lane guard, before the
   summarizeStmAppDiagnosis refusal fallthrough, and after the
   single-sat guard (the lanes are disjoint: one sat versus two).

2. Envelope collection\/assembly gates
(native-hs\/plan-model\/ModuleEnvelope.hs; import ModuleStmSatNest
(satNestShape, lowerCatchStmSatNestMethod, checkStmSatNestJoin,
stmSatNestPrivateMethodInfos); import ModuleStmNestedPrivateChild
(lowerNestedPrivateChildMethod, checkNestedPrivateChildJoin);
import ModuleStmNestedPrivateHandler
(lowerNestedPrivateHandlerMethods, checkNestedPrivateHandlerJoin)):

   helperLowerOne, beside the sat-lane guard: a nested-sat lane
   guarded by satNestShape through lowerCatchStmSatNestMethod
   (@Right [method]@ on success; the entry method alone — the child
   action method lowers through 'lowerNestedPrivateChildMethod' at
   @entryLabel+1@ and the handler triple through
   'lowerNestedPrivateHandlerMethods' at
   @entryLabel+2..entryLabel+4@ under the same entry binding).
   helperLowerOrdinary repeats the lane beside the sat-lane fallback
   guard. The @isRefBinding@ partitions admit the shape beside the
   existing STM application shapes.

   Collection join: beside the sat-lane method-equality gate that
   compares re-derived methods, add:

      case checkStmSatNestJoin doc req appAlt suppliedMethod of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM nested-sat join contradicts its source shape: " ++ why))

   plus the child and handler joins over the sibling-owned slices:

      case checkNestedPrivateChildJoin doc req appAlt childMethod of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM nested-sat child join contradicts its source shape: " ++ why))
      case checkNestedPrivateHandlerJoin doc req appAlt handlerMethods of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM nested-sat handler join contradicts its source shape: " ++ why))

   The collection files the four private rows from
   'stmSatNestPrivateMethodInfos' (child action at @entryLabel+1@,
   handler entry at @entryLabel+2@, handler force at @entryLabel+3@,
   handler word-result at @entryLabel+4@) and proves the entry
   method's infos carry only the entry row. All five supplied methods
   join under the one binding (one entry, one child, three handler).

3. Validator (native-hs\/plan-model\/FinishedMethod.hs; Root
review): admit exactly 'proposedStmSatNestAdmissions' into
admittedStatics beside the STM application slice (both triples are
already admitted there; the @Pap@ descriptor and cloning
constructor windows are exactly the scheduling sat-capture windows
the single-sat lane already emits). No checkFrameDiscipline change
is needed: the boolean-push role already pins the exact two-object
push window (receiver @Fiber@, two source-bound @Pap@ operands,
one frame-push static, the @IfNe@\/@reserveFailed@ failure return,
success edge re-entering the SAME child @Pap@ through
@Stm.enterNullaryAction@).

4. Makefile (beside native-stm-app-lower-check-build): an exact -i
closure build of
native-hs\/plan-model\/ModuleStmSatNestCheck.hs with its own owned
obj\/dumps (pure legs, no tools needed).
-}
