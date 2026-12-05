-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-entry int-forward wrapper lane for the four entry bindings in
-- the captured @CatchStmEntry@ frontend output (@entrySuccess@,
-- @entryHandlerDiscards@, @entryHandlerWrites@, @entryRetryBypass@).
--
-- SOURCE ONLY: this module recognizes the exact 'Jstg.Ast' shape and
-- mints complete methods through the EXISTING native scheduling\/case\/
-- capture machinery. It performs no producer\/collection\/envelope\/
-- validator edits (see the seam proposal below, which the parent
-- applies), never invents RTS APIs, and never weakens an existing
-- refusal.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@, @-O1@
-- worker\/wrapper split):
--
-- @
-- entrySuccess ds void = $wentrySuccess void
-- @
--
-- * each entry is a lifted reentrant closure of exactly two formals
--   (a provably dead int word formal plus one erased void formal),
--   with int result and no dead-end marker;
-- * the body is a direct @App@ of the owned @$w@ worker applied to the
--   void token only (the global @void#@ or the entry's own erased
--   void formal) — no sat let, because the worker takes no runtime
--   argument beyond the erased state token, so there is nothing to
--   capture; no @newTVar#@, no @readTVarIO#@, no arithmetic tail;
-- * the owned worker (@$wentrySuccess@ and siblings) is a
--   non-recursive top-level closure of exactly one formal (the
--   erased void formal); its body — the transact-then-observe spine
--   of the entry — stays sibling-owned. The entry only needs the
--   worker identity and its @infos@ placement.
--
-- No lane claims these wrappers today: the envelope scalar route
-- refuses the erased formal, so they fall through to the generic
-- closure skeleton. This lane owns them.
--
-- Lifted\/unlifted discipline: the entry binder is declared lifted
-- and the entry result rides the int word lane. The declared formal
-- arity is 2 (@["int","void"]@, ADR0018 counts the erased @VOID@
-- token) while the entry method takes 1W0R (the dead @ds@ word rides
-- @Fiber.w[0]@ into the entry and is ignored; nothing else rides the
-- banks) and the resume takes 1W0R (the delivered word in @w[0]@)
-- with 0W0R saved.
--
-- Explicit-stack discipline: no live Haskell value waits out an RTS
-- enter call in a Java local. The entry method builds the worker @Pap@
-- (through the existing 'satCaptureOps' cloning constructor with an
-- empty environment), reserves, installs the resume point, pushes
-- nothing else, and enters the worker through the generic
-- @Apply.applyVoid@ transfer. On normal return the resume method
-- publishes the delivered word into @Fiber.w[0]@ and returns the
-- dispatcher status @Abi.RETURN@ (2). The @MkSolo#@ wrap of the source
-- erases at lowering: words are never boxes.
--
-- Method set: exactly two methods under the shared entry binding,
-- the entry (@b\<E\>@, @Function@) plus the single word-result resume
-- (@b\<R\>@ with @R = E+1@, @ReturnPoint@, one incoming word, zero
-- saved refs). The collection join expects both methods under the one
-- binding through 'checkStmEntrySeqForwardJoin'.
module ModuleStmEntrySeqForward
  ( ForwardShape (..)
  , forwardShape
  , forwardFacts
  , forwardDiagnosis
  , forwardResumes
  , forwardMethodInfos
  , forwardResumeInfos
  , forwardOperandRefs
  , lowerStmEntrySeqForwardEntry
  , lowerStmEntrySeqForwardResume
  , lowerStmEntrySeqForwardMethods
  , proposedStmEntrySeqForwardAdmissions
  , checkStmEntrySeqForwardJoin
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , Entity (BindingEntity)
  , astItems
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
  , CaseResume (..)
  , bodyAltResumes
  )
import ModuleSchedSat
  ( SatCapture (SatCapture)
  , SatCaptureSite (SatCaptureSite)
  , satCaptureOps
  )

family :: String
family = "stm entry-seq forward"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted global void operand. Same
-- spelling the sibling STM lanes pin.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- ------------------------------------------------------- source gates

-- | The wanted identity names a top-level value of this document.
inModule :: AstDoc -> LM.Identity -> Bool
inModule doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && LM.identModule wanted == astModule doc
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | Locate one non-recursive top-level binding by full identity.
lookupTopEntry :: AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
lookupTopEntry doc wanted = case matches of
  [] -> Left (family ++ " entry is missing from the source document")
  [(False, binder, rhs)] -> Right (binder, rhs)
  [(True, _, _)] -> Left (family ++ " source entry belongs to a recursive binding group")
  _ -> Left (family ++ " entry is not unique in the source document")
  where
    matches :: [(Bool, AstBinder, AstRhs)]
    matches =
      [ row
      | AstBindGroup rec binds <- astItems doc
      , row@(_, binder, _) <- map (toRow rec) binds
      , bindingIdentity (binderIdent binder) == Just wanted
      ]
    toRow :: Bool -> AstBind -> (Bool, AstBinder, AstRhs)
    toRow rec (AstBind binder rhs) = (rec, binder, rhs)

-- | A top-level value identity from a binding position.
bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

-- | An int word formal: a local @v@-namespace binder carrying exactly
-- the int representation, under any name. Deadness (no occurrence in
-- the body) is proved separately in 'checkForwardApp': the entry
-- method stages no word for the worker, so a live formal would be
-- miscompiled, while the spelling of a dead one is meaningless.
isIntWordFormal :: AstBinder -> Bool
isIntWordFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "int"]
      && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | An erased local void formal: a @v@-namespace binder with no
-- representations.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | The void token at a site inside the entry scope: the erased
-- global @void#@ or the entry's own erased void formal.
isEntryVoid :: AstIdent -> AstBinder -> Bool
isEntryVoid tok entryFormal =
  tok == voidGlobal || tok == binderIdent entryFormal

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). The name collectors below
-- accumulate through a difference list instead of left-nested '(++)'
-- appends, so each body is traversed once; 'primCounts' fuses the
-- per-primop traversals into one frequency 'Map' shared by every
-- probe of that body. Emission order and refusal behavior are
-- unchanged.
-- | Every primop name occurring anywhere in an expression body.
collectOpNamesD :: AstExpr -> [String] -> [String]
collectOpNamesD expr rest = case expr of
  AstApp _ _ -> rest
  AstLit _ -> rest
  AstCon _ _ _ -> rest
  AstOp op _ _ _ -> case op of
    PrimOp name -> name : rest
    _ -> rest
  AstCase scrut _ _ alts ->
    collectOpNamesD scrut (foldr (\alt acc -> collectAltOpNamesD alt acc) rest alts)
  AstLet _ binds body ->
    foldr (\bind acc -> collectBindOpNamesD bind acc) (collectOpNamesD body rest) binds
  AstLetNoEscape _ binds body ->
    foldr (\bind acc -> collectBindOpNamesD bind acc) (collectOpNamesD body rest) binds
  AstTick _ body -> collectOpNamesD body rest

collectAltOpNamesD :: AstAlt -> [String] -> [String]
collectAltOpNamesD (AstAlt _ _ rhs) rest = collectOpNamesD rhs rest

collectBindOpNamesD :: AstBind -> [String] -> [String]
collectBindOpNamesD (AstBind _ rhs) rest = case rhs of
  AstClosure _ _ _ _ body _ _ -> collectOpNamesD body rest
  AstConRhs _ _ _ _ -> rest

-- | Occurrences of every primop in a body, indexed once per body.
primCounts :: AstExpr -> Map.Map String Int
primCounts body = Map.fromListWith (+) [(name, 1) | name <- collectOpNamesD body []]

-- ------------------------------------------------- spine shape proof

-- | Facts for one int-forward wrapper: the entry, the owned @$w@
-- worker applied directly to the void token, and the worker key.
data ForwardShape = ForwardShape
  { fsEntry :: LM.Identity
  , fsWorker :: AstIdent
  , fsWorkerKey :: LM.Identity
  } deriving (Eq, Show)

-- | Recognize an int-forward wrapper by its full inventory identity.
-- Generated names play no role.
forwardShape :: AstDoc -> LM.Identity -> Bool
forwardShape doc wanted =
  either (const False) (const True) (forwardDiagnosis doc wanted)

-- | Total recognition over 'forwardDiagnosis'.
forwardFacts :: AstDoc -> LM.Identity -> Maybe ForwardShape
forwardFacts doc wanted =
  either (const Nothing) Just (forwardDiagnosis doc wanted)

-- | Diagnose one identity against the int-forward family: 'Right'
-- carries the entry, worker and worker-key facts; 'Left' names the
-- first source deviation.
forwardDiagnosis :: AstDoc -> LM.Identity -> Either String ForwardShape
forwardDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " entry is not a closure")
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " entry is not a reentrant closure"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " entry binder is not lifted"))
      (wordFormal, voidFormal) <- case args of
        [first, second]
          | isIntWordFormal first && isVoidFormal second -> Right (first, second)
          | otherwise -> Left (family ++ " formals are not one int word plus one erased void token")
        _ -> Left (family ++ " formals are not one int word plus one erased void token")
      unless (typeReps == Just [AstRep "int"])
        (Left (family ++ " entry result is not the int word lane"))
      unless (deadEnd == Nothing)
        (Left (family ++ " entry carries a dead-end marker"))
      unless (free == [])
        (Left (family ++ " entry closes over a free variable"))
      (workerIdent, workerKey) <-
        checkForwardApp doc body wordFormal voidFormal
      checkWorker doc workerIdent
      -- See Note [B3 Native Plan Stm Perf]: one frequency index per
      -- body serves all four probes instead of four traversals.
      let primIx = primCounts body
          countPrimIx name = Map.findWithDefault 0 name primIx
      unless (countPrimIx "newTVar#" == 0)
        (Left (family ++ " entry binds a newTVar site"))
      unless (countPrimIx "readTVarIO#" == 0)
        (Left (family ++ " entry binds a readTVarIO site"))
      unless (countPrimIx "*#" == 0)
        (Left (family ++ " entry binds a multiply site"))
      unless (countPrimIx "+#" == 0)
        (Left (family ++ " entry binds an add site"))
      Right (ForwardShape wanted workerIdent workerKey)

-- | The wrapper body: a direct @App@ of the owned @$w@ worker applied
-- to the single void token (no sat let — the worker takes no runtime
-- argument, so there is nothing to capture). The application fun must
-- be an owned top-level value; a local spine variable refuses here,
-- never downstream.
checkForwardApp :: AstDoc -> AstExpr -> AstBinder -> AstBinder
  -> Either String (AstIdent, LM.Identity)
checkForwardApp doc body wordFormal voidFormal = case body of
  AstApp fun [arg] -> do
    -- The entry method stages no word for the worker, so the int
    -- formal must occur nowhere in the admitted body: dead by proof
    -- over the whole application (callee and operand), never by
    -- spelling. This fires before the token gate, so a live formal
    -- reports liveness instead of a downstream token mismatch.
    unless (binderIdent wordFormal `notElem` (fun : [tok | AstVar tok <- [arg]]))
      (Left (family ++ " int word formal is live in the wrapper body"))
    case arg of
      AstVar tok ->
        unless (isEntryVoid tok voidFormal)
          (Left (family ++ " void token is not the erased void token"))
      AstLitArg _ ->
        Left (family ++ " void token is not the erased void token")
    workerKey <- case bindingIdentity fun of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " worker is not an owned top-level value")
    Right (fun, workerKey)
  AstApp _ _ ->
    Left (family ++ " application is not the single void application")
  AstLet _ _ _ ->
    Left (family ++ " body binds a sat let")
  AstLetNoEscape _ _ _ ->
    Left (family ++ " body binds a sat let")
  _ -> Left (family ++ " body is not the direct worker application")

-- | The applied worker: an owned non-recursive top-level closure of
-- exactly one formal (the erased void formal — the worker takes no
-- runtime argument). The worker body itself stays sibling-owned; the
-- entry only needs its arity and its @infos@ placement.
checkWorker :: AstDoc -> AstIdent -> Either String ()
checkWorker doc worker = do
  key <- case bindingIdentity worker of
    Just key -> Right key
    Nothing -> Left (family ++ " worker is not a top-level value")
  unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
    (Left (family ++ " worker is outside the source module"))
  (_, rhs) <- lookupTopEntry doc key
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " worker is not a closure")
    AstClosure update _ _ args _ _ _ -> do
      unless (update == "reentrant")
        (Left (family ++ " worker is not a reentrant closure"))
      case args of
        [voidFormal]
          | isVoidFormal voidFormal -> Right ()
          | otherwise -> Left (family ++ " worker does not take exactly one erased void formal")
        _ -> Left (family ++ " worker does not take exactly one erased void formal")

-- ------------------------------------------------- request gates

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

-- | Only the case constructor carries the entry plus its resume
-- claim. The plain, let, lexical, algebraic and lifecycle
-- constructors carry no resume the lowering could install; they
-- refuse here.
isCaseAlt :: RefBodyAlt -> Bool
isCaseAlt RefCaseBodyAlt{} = True
isCaseAlt _ = False

-- | The @infos@ index of the owned @$w@ worker: a function placement
-- row with a valid label and exactly the one source void formal. The
-- worker result representation is sibling-owned and never constrains
-- the caller.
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
          Just 1 -> Right (fromInteger l)
          _ -> Left (family ++ " worker placement arity is not the single void formal")
        _ -> Left (family ++ " worker has no valid label")
    [] -> Left (family ++ " request has no worker placement row")
    _ -> Left (family ++ " request has duplicate worker placement rows")

-- ------------------------------------------------- RTS triples

-- | The exact runtime triple this lowering emits. The transfer is
-- already admitted; the seam files no new static.
--
-- @Apply.applyVoid@ (@Apply.java@: void-step entry of a 1-void @Pap@
-- through @Apply.applyVoid@, delivering the worker's unboxed int into
-- the word bank for the resume).
applyVoidTriple :: (String, String, String)
applyVoidTriple =
  ("ghcjvm.rts.Apply", "applyVoid"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The proposed STM admissions this spine emits: none. The entry
-- enters a pure worker through the already-admitted generic void
-- transfer, so the validator needs no new admission and no new role.
proposedStmEntrySeqForwardAdmissions :: [(String, String, String)]
proposedStmEntrySeqForwardAdmissions = []

-- ------------------------------------------------- method infos

-- | The resume claim the request carries: the word-result @CaseResume@
-- at @entryLabel+1@ with no incoming refs, no saved refs and one
-- result word (the worker's unboxed int in @w[0]@). The collection
-- resume rule derives its row from this claim exactly like the sibling
-- word-call resume.
forwardResumes :: Integer -> [CaseResume]
forwardResumes entryLabel =
  [ CaseWordResultResume (entryLabel + 1) 0 0 1
  ]

-- | The entry @Function@ row (declared arity 2: the dead @ds@ word
-- plus the erased void token; one incoming word, nothing else) plus
-- the single word-result resume @ReturnPoint@ row the parent files.
-- The resume derivation matches the collection rule for
-- @CaseWordResultResume@ rows byte-for-byte (arity @1@, @1W0R@
-- incoming, @0W0R@ saved).
forwardMethodInfos :: Integer -> [MethodInfo]
forwardMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 2 1 0 0 0 False
  , MethodInfo (fromInteger (entryLabel + 1)) ReturnPoint ("b" ++ show (entryLabel + 1)) 1 1 0 0 0 False
  ]

-- | The sibling-owned resume @ReturnPoint@ row alone (the row the
-- entry method must not double-file, mirroring the sat private-row
-- rule).
forwardResumeInfos :: Integer -> [MethodInfo]
forwardResumeInfos entryLabel = drop 1 (forwardMethodInfos entryLabel)

-- | The operand reference the producer covers: the applied owned @$w@
-- worker alone (the void token is erased and never a reachability
-- edge).
forwardOperandRefs :: ForwardShape -> Maybe [LM.Identity]
forwardOperandRefs shape = Just [fsWorkerKey shape]

-- ------------------------------------------------- lowering prelude

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry and resume labels and the worker @infos@
-- index. Every lowering entry point runs this prelude, so a forged
-- alternative refuses before any method is minted.
forwardPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (ForwardShape, Int, Int, Int)
forwardPrelude doc req alt = do
  unless (isCaseAlt alt)
    (Left (family ++ " application alternative is not a case-resume body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- forwardDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let resume = label + 1
  unless (toInteger resume <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == forwardResumes (toInteger label))
    (Left (family ++ " body alternative resumes disagree with the forward protocol"))
  unless (rbaKind alt == Function && rbaArity alt == 2
      && rbaArgSpells alt == ["int", "void"]
      && rbaResultReps alt == ["int"]
      && rbaRefs alt == [fsWorkerKey shape]
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == fsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkEntryRow alt entryRow shape
  workerLabel <- workerRowLabel req (fsWorkerKey shape)
  unless (workerLabel /= resume)
    (Left (family ++ " worker label collides with the resume placement"))
  Right (shape, label, resume, workerLabel)
  where
    checkEntryRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 2 && mbArgReps row == Just ["int", "void"]
          && mbResultReps row == Just ["int"]
          && mbRefs row == [fsWorkerKey shape_] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["int", "void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by the entry method: 0 module, 1 fiber, 2 the
-- dead int word (ignored — the worker takes no runtime argument),
-- 3-5 the @Pap@ env scratch arrays, 6 the action @Pap@.
wordsSlot, refsSlot, tagsSlot, actionSlot :: Int
wordsSlot = 3
refsSlot = 4
tagsSlot = 5
actionSlot = 6

-- | Slot plan, shared by the resume method: 2 the unboxed result
-- int. The delivered word rides the stack from @w[0]@, never a local.
wordSlot :: Int
wordSlot = 2

-- | The module-table @infos@ load window for one label.
loadInfo :: String -> Int -> [FinishedOp]
loadInfo owner idx =
  [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx, FArrayLoad
  ]

-- | Lower the entry method @b\<E\>@: the worker @Pap@ through the
-- existing capture interface (empty environment — the worker closes
-- over nothing), the explicit reserve plus the resume-point install
-- on the Haskell stack, and the generic @Apply.applyVoid@ entry of
-- the worker. No continuation runs here: on normal return the resume
-- publishes the delivered word.
lowerStmEntrySeqForwardEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqForwardEntry doc req alt = do
  (shape, label, resume, workerLabel) <- forwardPrelude doc req alt
  let owner = ownerOf doc
      resLabel = "b" ++ show label ++ "res"
      info = MethodInfo label Function ("b" ++ show label) 2 1 0 0 0 False
      site = SatCaptureSite
        (loadInfo owner workerLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo owner workerLabel)
        wordsSlot refsSlot tagsSlot actionSlot 7
  captureOps <- case satCaptureOps (SatCapture (fsWorker shape) [] [] 1) [] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " worker capture disagrees with source: " ++ why)
  let (applyOwner, applyName, applyDesc) = applyVoidTriple
      code = [FLabel ("b" ++ show label)]
        ++ captureOps
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
           , FIfNe resLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel resLabel
           , FLoadRef 1
           ]
        ++ loadInfo owner resume
        ++ [ FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1, FLoadRef actionSlot
           , FInvokeStatic applyOwner applyName applyDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (fsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 7 [info] code)

-- | Lower the resume @b\<R\>@: discard the return point, stage the
-- worker's unboxed int from @w[0]@, publish it back into @Fiber.w[0]@
-- as the entry's int result, and return the dispatcher status
-- @Abi.RETURN@ (2). Reserve budget @(0,0)@: no pushed saves, and the
-- resume pushes nothing. The resume never casts: the staged value is
-- the worker's delivered word, never a lifted box.
lowerStmEntrySeqForwardResume :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqForwardResume doc req alt = do
  (shape, _, resume, _) <- forwardPrelude doc req alt
  let owner = ownerOf doc
      okLabel = "b" ++ show resume ++ "ok"
      info = MethodInfo resume ReturnPoint ("b" ++ show resume) 1 1 0 0 0 False
      code = [FLabel ("b" ++ show resume)]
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
           , FStoreWord wordSlot
           , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0, FLoadWord wordSlot, FArrayStoreLong
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (fsEntry shape)
    owner
    ("b" ++ show resume) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 4 [info] code)

-- | Lower the whole spine: the entry method plus the single
-- word-result resume method, in label order, under the shared entry
-- binding.
lowerStmEntrySeqForwardMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerStmEntrySeqForwardMethods doc req alt = do
  entry <- lowerStmEntrySeqForwardEntry doc req alt
  resume <- lowerStmEntrySeqForwardResume doc req alt
  Right [entry, resume]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqForwardJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqForwardJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqForwardMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

The int-forward wrapper carries no new runtime triple
(@Apply.applyVoid@, @Pap.descriptor@\/@Pap@ init are all already
admitted), so the validator needs no new admission and no new frame
role: the entry passes the generic reserve-before-push entry role and
the resume passes the generic pop\/no-cast word-resume window exactly
like the sibling word-call resume.

1. Produce skeleton (native-hs\/plan\/ModuleProduce.hs, beside
the bypass guards; import ModuleStmEntrySeqForward (forwardFacts,
forwardOperandRefs, forwardResumes, forwardShape)):

    -- The int-forward wrapper owns the entry block plus its single
    -- word-result resume row at @L+1@: the entry applies the owned
    -- $w worker to the void token and the resume publishes the
    -- delivered word (see 'forwardDiagnosis'). The assembler pins
    -- @labels == [label, label + 1]@ against this reservation,
    -- beside the bypass guards and ahead of the STM diagnosis
    -- refusal and the caseShape fallthrough. The discriminator is
    -- disjoint from the bypass lanes by proven family (direct worker
    -- application versus atomically scrutinee or worker-case
    -- scrutinee), so no lane can swallow another.
    else if forwardShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])

   Produce dispatch (guard chain beside the bypassShape line):

      -- The int-forward wrapper assembles beside the bypass lanes
      -- and ahead of the STM diagnosis refusal below. Its
      -- discriminator is disjoint from the bypass lanes by proven
      -- family, so order between them carries no misroute meaning.
      else if forwardShape doc ident then assembleForwardAlt ident entryGlobal blockGlobals

   Assembler (beside assembleBypassAlt; placement owns two contiguous
   labels, the entry plus its one word-result resume):

    assembleForwardAlt ident_ label labels = do
      unless (labels==[label,label+1]) (Left "STM int-forward wrapper placement needs the entry plus its resume label")
      shape <- case forwardFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM int-forward placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case forwardOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM int-forward operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["int","void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["int","void"] [] Nothing))
          alt=RefCaseBodyAlt ident_ label Function 2 (fromInteger label) operandRefs [] ["int","void"] ["int"]
            (forwardResumes (toInteger label))
      pure (ident_,binding,Nothing,Just alt)

   Both the skeleton pin and the guard sit beside their bypass
   counterparts, before the summarizeStmAppDiagnosis refusal
   fallthrough and before the caseShape fallthrough.

2. Collection (native-hs\/plan\/ModuleCollection.hs): the
resume claim row for forward alternatives derives from
'bodyAltResumes' exactly like entry-seq REF-case resumes (the
existing 'claims ++ schedPrivs == expected' check gains a forward
alternative: expected claims are the entry info plus
'forwardResumeInfos' for the proven shape — one
@CaseWordResultResume@ row (@R@: 1 incoming word, 0 saved) — and
both supplied methods join under the one binding through
'checkStmEntrySeqForwardJoin'). The entry method must not
double-file the resume row: its infos carry only the entry row. The
worker label must avoid the resume label.

    else if forwardShape doc (cmBinding cm)
    then case forwardFacts doc (cmBinding cm) of
      Just _ -> Right (collectionInfo cm : forwardResumeInfos (cmLabel cm))
      Nothing -> Left ("collection STM int-forward placement without a source-proven shape: "
        ++ LM.prettyIdentity (cmBinding cm))

3. Envelope (native-hs\/plan\/ModuleEnvelope.hs): the forward
lane guard plus join gate beside the bypass guards
('lowerStmEntrySeqForwardMethods' in the library lane and in the
assembly re-derivation lane, 'checkStmEntrySeqForwardJoin' in
'joinForward' beside 'joinBypass'). The forward guard is disjoint
from the bypass guards by discriminator ('forwardShape' versus
'bypassShape'\/'bypassBranchShape').

   Library lane (beside the bypass entry lane):

    | [forwardAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, forwardShape doc ident] =
        case lowerStmEntrySeqForwardMethods doc req forwardAlt of
          Right forwardMethods -> case checkStmEntrySeqForwardJoin doc req forwardAlt forwardMethods of
            Right () -> Right forwardMethods
            Left why -> Left (InvalidDocument ("library STM int-forward wrapper contradicts its source shape: " ++ why))
          Left why -> Left (InvalidDocument ("library STM int-forward wrapper contradicts its source shape: " ++ why))

   Ordinary lane (beside the bypass entry re-derivation):

    Nothing | Just forwardAlt <- lookupAlt ident, forwardShape doc ident ->
      case lowerStmEntrySeqForwardMethods doc req forwardAlt of
        Right forwardMethods -> Right forwardMethods
        Left why -> Left (InvalidDocument ("library STM int-forward wrapper contradicts its source shape: " ++ why))

   Join gate (beside joinBypass; add @mapM_ joinForward placed@):

    joinForward (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, forwardShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _] -> case checkStmEntrySeqForwardJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM int-forward wrapper join contradicts its source shape: " ++ why)
          _ -> Left ("library STM int-forward wrapper binding without exactly two joined methods: "
            ++ LM.prettyIdentity ident)

   Import line:

    import ModuleStmEntrySeqForward (checkStmEntrySeqForwardJoin, forwardShape, lowerStmEntrySeqForwardMethods)

4. Validator (native-hs\/plan\/FinishedMethod.hs; Root
review): no change required. The entry emits only the admitted
'Apply.applyVoid' triple (plus the cloning-constructor @Pap@
descriptor triple); the resume emits no runtime reference at all
(raw @w[0]@-stage plus @Abi.RETURN@ return for the dispatcher loop).
'checkFrameDiscipline' admits both tails through the existing
generic reserve-before-push entry role and the pop\/no-cast
word-resume window.

5. Makefile (beside native-stm-entry-seq-bypass-check-build): an
exact -i closure build of
native-hs\/plan\/ModuleStmEntrySeqForwardCheck.hs with its own
owned obj\/dumps (pure legs, no tools needed):

    .PHONY: native-stm-entry-seq-forward-check-build
    .NOTPARALLEL: native-stm-entry-seq-forward-check-build
    native-stm-entry-seq-forward-check-build: ## Strict int-forward wrapper checks (exact -i closure plan, jstg, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
    	@set -eu; \
    	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqforwardcheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-forward-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
    	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
    	  -package base \
    	  -inative-hs/plan -inative-hs/jstg -inative-hs/driver \
    	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-forward-check \
    	  -main-is Main \
    	  native-hs/plan/ModuleStmEntrySeqForwardCheck.hs \
    	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-forward-check"
-}
