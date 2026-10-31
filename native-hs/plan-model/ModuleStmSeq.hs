-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the closed STM terminal-worker family.
--
-- The production frontend captures three closed terminal workers in
-- @CatchStmEntry@: a @discardBody@-style worker whose only body cases
-- on @writeTVar# tv value token@ and continues with a direct nullary
-- application of a proven raise CAF; a @lvl3@-style nullary CAF whose
-- only body raises a top-level con-static payload; and a @retryBody@-style
-- worker whose only body applies @retry#@ to the void token, plus the
-- @$wsuccessBody@-style write-then-value sibling returning the inline
-- literal payload. Each helper
-- recognizes exactly its closed, source-derived shape and emits its
-- complete one-method tail through the exact RTS triples
-- @Stm.writeTVar@, @RaiseOps.raise@ and @Stm.retry@. Dispatch is on the
-- validated source shape and full inventory identity, never on generated
-- binding names.
--
-- Capture truth (production @CatchStmEntry@ capture @00f3bcc6@, -O1):
--
-- * @discardBody@ carries @type_reps ["lifted"]@, @dead_end true@, formals
--   @tv@ (@unlifted@) plus @void@ (erased), scrutinee @writeTVar#@ with
--   @(tv, lvl4, void#)@, case binder @s1@ (erased), one @arity 0 multi@
--   alternative on @(##)@ with zero binders, and continuation @App lvl3 []@.
-- * @lvl3@ is @updatable@\/@caf@ with no formals, body @raise# [lvl2]@,
--   @type_reps ["lifted"]@, and NO @dead_end@ field (absent, not false).
-- * @retryBody@ is @reentrant@ with one erased @void@ formal, body
--   @retry# [void#]@, @dead_end true@, @type_reps ["lifted"]@.
-- * The state token in both the @writeTVar#@ scrutinee and the @retry#@
--   operand is the canonical global @void#@ (@ghc-internal@\/
--   @GHC.Internal.Prim@, externals row @reps []@), NOT the erased @void@
--   formal. Both spellings name the same void token, so both are
--   admitted; anything else refuses.
-- * @$wsuccessBody@ shares the reentrant @[tv, void]@ formals, the exact
--   @writeTVar# (tv, lvl, void#)@ scrutinee with empty result reps and
--   the single binderless @(##)@ alternative, but returns the VALUE
--   @MkSolo# n@ (an inline literal con application, @type_reps ["int"]@,
--   no @dead_end@ field): the write-then-value sibling. Its tail
--   performs the same @Stm.writeTVar@ effect through the con-static
--   window, then delivers the independent signed64 literal as the word
--   result in @Fiber.w[0]@ and returns the dispatcher status
--   @Abi.RETURN@ (2) via @FLdcInt 2@ + @ireturn@; no RTS static mints
--   values. The written operand is an independently chosen lifted
--   con-static reference while the returned value is the independently
--   chosen inline literal: no rule couples them, and the written
--   constructor is never required to be @I#@. Never generalized by
--   binder-name guessing; the existing write-seq predicate is untouched.
-- * A @writeTVar#@ case with any other non-raise continuation keeps the
--   scrutinee shape but is NOT a write-seq member: that lowering
--   reports the deferred value-continuation message and points at
--   'stmWriteSeqScrutShape'. Literal-@MkSolo#@ continuations belong to
--   the write-value family instead.
--
-- Validator status: the two @Stm@ triples below are proposed in
-- 'proposedStmAdmissions' (signatures verified against @Stm.java@
-- lines 44 and 53) and admitted by the shared wiring in
-- @FinishedMethod.admittedStatics@, with the @TVar@ cast window in
-- 'checkTVarCastWindows' and the @TVar@ cast-target admission in
-- 'checkOp'. No other @Stm@ entry admits.
--
-- Downstream note: the raise-CAF worker pairs @KindCaf@ placement with a
-- @RefBodyAlt@ alternative (formal arity 0, no formals). Consumers that
-- assume alternatives only accompany @KindFunction@ rows must handle the
-- @KindCaf@-plus-alternative combination explicitly.
module ModuleStmSeq
  ( StmWriteSeqShape (..)
  , stmWriteSeqShape
  , stmWriteSeqFacts
  , stmWriteSeqDiagnosis
  , stmWriteSeqScrutShape
  , lowerStmWriteTailMethod
  , StmWriteValueShape (..)
  , stmWriteValueShape
  , stmWriteValueFacts
  , stmWriteValueDiagnosis
  , sourceWriteValueParts
  , lowerStmWriteValueMethod
  , unitConIdent
  , valuePayload
  , isConStatic
  , isVoidToken
  , conStaticSlot
  , StmRaiseCafShape (..)
  , stmRaiseCafShape
  , stmRaiseCafFacts
  , stmRaiseCafDiagnosis
  , lowerStmRaiseCafMethod
  , StmRetryShape (..)
  , stmRetryShape
  , stmRetryFacts
  , stmRetryDiagnosis
  , lowerStmRetryMethod
  , checkStmSeqJoin
  , proposedStmAdmissions
  ) where

import Control.Monad (unless)
import Text.Read (readMaybe)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function, Thunk)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstApp, AstCase, AstOp, AstCon)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep, repSpelling)
  , AstRhs (AstClosure, AstConRhs)
  , AstLiteral (NumberLiteral)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , Entity (BindingEntity, ConstructorEntity)
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , BodyInfo (..)
  )

-- ---------------------------------------------------------------- shared

-- | The two exact RTS triples this family tail-calls, pending admission
-- in the finished-method validator.
proposedStmAdmissions :: [(String, String, String)]
proposedStmAdmissions =
  [ ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")
  , ("ghcjvm.rts.Stm", "retry", "(Lghcjvm/rts/Fiber;)I")
  ]

writeTVarTriple :: (String, String, String)
writeTVarTriple = ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")

retryTriple :: (String, String, String)
retryTriple = ("ghcjvm.rts.Stm", "retry", "(Lghcjvm/rts/Fiber;)I")

raiseTriple :: (String, String, String)
raiseTriple = ("ghcjvm.rts.RaiseOps", "raise", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The canonical CAF ENTER: forcing the Loader-registered Thunk cell
-- through @Apply.applyVoid@ runs @Thunk.enter@ (UPDATE frame,
-- blackhole, exception-sharing). The reserve-before-claim headroom for
-- the void-frame claim lives inside @applyVoid@ itself.
applyTriple :: (String, String, String)
applyTriple = ("ghcjvm.rts.Apply", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The canonical global void token (@ghc-internal@\/@GHC.Internal.Prim@
-- @void#@), as carried by the production capture scrutinees.
globalVoidToken :: AstIdent
globalVoidToken = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

-- | The unit constructor (@(##)@) alternative marker.
unitConIdent :: AstIdent
unitConIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

checkTopIdentity :: String -> AstDoc -> LM.Identity -> Either String ()
checkTopIdentity family doc wanted = unless
  (LM.identEntity wanted == "binding" && LM.identUnit wanted == astUnit doc
    && LM.identModule wanted == astModule doc && LM.identNs wanted == "v"
    && not (null (LM.identName wanted)))
  (Left (family ++ " entry identity is outside the source module inventory"))

singletonClosure :: String -> AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
singletonClosure family doc wanted = case
    [(recursive, b, r) | AstBindGroup recursive binds <- astItems doc, AstBind b r <- binds
      , bindingIdentity (binderIdent b) == Just wanted] of
  [(False, b, r)] -> Right (b, r)
  [] -> Left (family ++ " entry is missing from the source document")
  [_] -> Left (family ++ " source entry belongs to a recursive binding group")
  _ -> Left (family ++ " entry is not unique in the source document")

-- | A top-level binding whose right-hand side is a static constructor
-- allocation (the @lvl@ family: @AstConRhs@ with @kind "con"@).
isConStatic :: AstDoc -> AstIdent -> Bool
isConStatic doc ident = any match (astItems doc)
  where
    match (AstBindGroup False [AstBind b (AstConRhs _ _ _ _)]) = binderIdent b == ident
    match _ = False

-- | Either void-token spelling: the erased local formal or the canonical
-- global @void#@ token (both carry empty representations).
isVoidToken :: AstIdent -> AstIdent -> Bool
isVoidToken formal tok = tok == formal || tok == globalVoidToken

bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

validLocal :: AstIdent -> Bool
validLocal ident = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
  _ -> False

validUnliftedLocal :: AstBinder -> Bool
validUnliftedLocal (AstBinder ident reps _) = validLocal ident && reps == [AstRep "unlifted"]

validVoidBinder :: AstBinder -> Bool
validVoidBinder (AstBinder ident reps _) = validLocal ident && null reps

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c

ownerOf :: AstDoc -> String
ownerOf doc = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)

-- | Con-static slot: the exact index of the value identity in the
-- request statics, whose row must carry the @static@ lifetime.
conStaticSlot :: String -> ModuleRequest -> LM.Identity -> Either String Int
conStaticSlot family req key =
  case [(n, LM.staticEntryKind row) | (n, row) <- zip [0..] (mrStatics req), LM.staticEntryId row == key] of
    [(slot, "static")] -> Right slot
    [] -> Left (family ++ " value has no con-static slot in the request statics")
    [(_, kind)] -> Left (family ++ " con-static row carries the wrong lifetime: " ++ kind)
    _ -> Left (family ++ " value has duplicate con-static rows in the request statics")

checkHashes :: String -> ModuleRequest -> Either String ()
checkHashes family req =
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left (family ++ " request lacks source and document hashes"))

checkPlacementCounts :: String -> ModuleRequest -> RefBodyAlt -> Either String ()
checkPlacementCounts family req alt =
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left (family ++ " source entry is not placed by the request inventory"))

checkLabelIndex :: String -> RefBodyAlt -> Either String Int
checkLabelIndex family alt = do
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (family ++ " source label and info index disagree"))
  Right (fromInteger (rbaLabel alt))

-- ------------------------------------------------------- write-then-raise

data StmWriteSeqShape = StmWriteSeqShape
  { swsEntry :: LM.Identity
  , swsTv :: AstIdent
  , swsValue :: LM.Identity
  , swsTarget :: LM.Identity
  -- | Formal spells derived from the source binders: the tv formal
  -- spelling plus @"void"@ for the erased token (the
  -- @ModuleProduce.formalArgReps@ rule for @[]@ reps). The declared
  -- formal arity is @length@ of this list, never a mirrored constant.
  , swsSpells :: [String]
  } deriving (Eq, Show)

-- | Recognize a write-then-raise worker by its full inventory identity.
stmWriteSeqShape :: AstDoc -> LM.Identity -> Bool
stmWriteSeqShape doc wanted = either (const False) (const True) (sourceWriteShape doc wanted)

-- | Total recognition over 'stmWriteSeqDiagnosis'.
stmWriteSeqFacts :: AstDoc -> LM.Identity -> Maybe StmWriteSeqShape
stmWriteSeqFacts doc wanted = either (const Nothing) Just (sourceWriteShape doc wanted)

-- | Diagnose one identity against the write-then-raise family.
stmWriteSeqDiagnosis :: AstDoc -> LM.Identity -> Either String StmWriteSeqShape
stmWriteSeqDiagnosis = sourceWriteShape

-- | The @writeTVar#@ case shape regardless of continuation: holds for any
-- continuation once the case spine (formals, scrutinee, binder and the
-- single empty @(##)@ alternative) is proven.
stmWriteSeqScrutShape :: AstDoc -> LM.Identity -> Bool
stmWriteSeqScrutShape doc wanted = either (const False) (const True) (sourceWriteParts doc wanted)

sourceWriteShape :: AstDoc -> LM.Identity -> Either String StmWriteSeqShape
sourceWriteShape doc wanted = do
  (_, tvB, valKey, cont) <- sourceWriteParts doc wanted
  tvSpell <- case binderReps tvB of
    [rep] -> Right (repSpelling rep)
    _ -> Left "stm write-seq tv formal carries no single representation"
  targetKey <- case cont of
    AstApp target [] -> do
      key <- case bindingIdentity target of
        Just key -> Right key
        Nothing -> Left "stm write-seq continuation target is not a top-level value"
      unless (key /= wanted)
        (Left "stm write-seq continuation target is its own entry")
      Right key
    AstApp _ _ -> Left "stm write-seq continuation is not a direct nullary application"
    _ -> Left "stm write-seq continuation is not a direct nullary application"
  unless (stmRaiseCafShape doc targetKey)
    (Left "stm write-seq continuation target is not a proven raise CAF worker")
  Right (StmWriteSeqShape wanted (binderIdent tvB) valKey targetKey [tvSpell, "void"])

-- | Validate the closed closure header and the full @writeTVar#@ case
-- spine, returning the entry binder, the tv formal, the con-static value
-- key and the raw continuation expression.
sourceWriteParts :: AstDoc -> LM.Identity -> Either String (AstBinder, AstBinder, LM.Identity, AstExpr)
sourceWriteParts doc wanted = do
  checkTopIdentity "stm write-seq" doc wanted
  (binder, rhs) <- singletonClosure "stm write-seq" doc wanted
  case rhs of
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left "stm write-seq entry is not a closed dead-end reentrant closure")
      unless (null free)
        (Left "stm write-seq entry closes over free variables")
      (tvB, voidB) <- case args of
        [first, second]
          | validUnliftedLocal first && validVoidBinder second -> Right (first, second)
        _ -> Left "stm write-seq formals are not one unlifted tv plus one erased void token"
      unless (typeReps == Just [AstRep "lifted"])
        (Left "stm write-seq result is not lifted")
      unless (deadEnd == Just True)
        (Left "stm write-seq entry lacks the proven dead-end marker")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm write-seq source entry is not a lifted function closure")
      case body of
        AstCase scrut caseBinder (MultiAlt 0) [alt] -> do
          unless (validVoidBinder caseBinder)
            (Left "stm write-seq case binder is not an erased void token")
          valKey <- case scrut of
            AstOp (PrimOp "writeTVar#") [AstVar tvVar, AstVar valVar, AstVar tokVar] [] Nothing -> do
              unless (tvVar == binderIdent tvB)
                (Left "stm write-seq operation does not write its own tv formal")
              key <- case bindingIdentity valVar of
                Just key -> Right key
                Nothing -> Left "stm write-seq value is not a top-level binding"
              unless (isConStatic doc valVar)
                (Left "stm write-seq value is not a top-level con-static binding")
              unless (isVoidToken (binderIdent voidB) tokVar)
                (Left "stm write-seq state token is not the void token")
              Right key
            AstOp (PrimOp "writeTVar#") _ _ _ ->
              Left "stm write-seq scrutinee is not the exact direct primop shape"
            AstOp (PrimOp name) _ _ _ ->
              Left ("stm write-seq scrutinee is not the writeTVar# primop: " ++ name)
            _ -> Left "stm write-seq scrutinee is not the exact direct primop shape"
          cont <- case alt of
            AstAlt (DataAlt conIdent) [] cont_
              | conIdent == unitConIdent -> Right cont_
            AstAlt (DataAlt _) [] _ ->
              Left "stm write-seq alternative is not the single empty (##) unit alternative"
            AstAlt (DataAlt _) (_ : _) _ ->
              Left "stm write-seq unit alternative carries binders"
            _ -> Left "stm write-seq alternative is not the single empty (##) unit alternative"
          Right (binder, tvB, valKey, cont)
        _ -> Left "stm write-seq body is not the writeTVar# unit case"
    _ -> Left "stm write-seq entry is not a closure"

-- | Re-derive the exact source closure and all request placement metadata,
-- then emit its complete terminal method: the @TVar@ bank read, the
-- exact @Stm.writeTVar@ effect through the module @statics@ window,
-- then the canonical CAF ENTER of the source-proven raise CAF through
-- its Loader-registered static cell plus the status return. The tail
-- never loads a body @Info@ or sets @Fiber.next@ directly: that would
-- bypass the canonical Thunk cell (UPDATE, blackhole and
-- exception-sharing live in @Thunk.enter@, reached through
-- @Apply.applyVoid@). The tail writes no banks and pushes no frames,
-- so no explicit reserve precedes it; the reserve-before-claim
-- headroom for the void-frame claim lives inside @Apply.applyVoid@
-- itself (@reserve(0,1)@ before the claim).
--
-- ADR 0018 counts every post-unarise formal, including the erased
-- @VOID@ token: the declared formal arity is 2 (@[tvRep, void]@) while
-- the physical lanes stay 0W1R (only the @TVar@ rides @r[0]@).
lowerStmWriteTailMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmWriteTailMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm write-seq request module differs from its source document")
  checkHashes "stm write-seq" req
  checkPlacementCounts "stm write-seq" req alt
  shape <- case stmWriteSeqDiagnosis doc (rbaIdent alt) of
    Right shape -> Right shape
    Left err
      | stmWriteSeqScrutShape doc (rbaIdent alt) ->
          Left "stm write-seq continuation is not a proven raise CAF worker; the writeTVar# scrut shape holds but value continuations stay deferred"
      | otherwise -> Left err
  let spells = swsSpells shape
  label <- checkLabelIndex "stm write-seq" alt
  unless (rbaKind alt == Function && rbaArity alt == length spells
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["lifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "stm write-seq body alternative disagrees with the source contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == swsEntry shape] of
    [binding] -> Right binding
    [] -> Left "stm write-seq request has no binding placement row"
    _ -> Left "stm write-seq request has duplicate binding placement rows"
  checkWritePlacement shape alt row
  targetRow <- case [binding | binding <- mrBindings req, mbId binding == swsTarget shape] of
    [binding] -> Right binding
    [] -> Left "stm write-seq request has no target placement row"
    _ -> Left "stm write-seq request has duplicate target placement rows"
  unless (mbKind targetRow == LM.KindCaf)
    (Left "stm write-seq target placement is not a CAF")
  -- Canonical CAF registry join: the target's Loader-registered static
  -- cell. The writer builds the cell from this row (declared-THUNK
  -- requirement); the tail ENTERs the cell, never a body Info.
  cafSlot <- case
    [(slot, LM.staticEntryKind entry) | (slot, entry) <- zip [0..] (mrStatics req)
      , LM.staticEntryId entry == swsTarget shape] of
    [(slot, "caf")] -> Right slot
    [(_, kind)] -> Left ("stm write-seq target static row is not a CAF cell: " ++ kind)
    [] -> Left "stm write-seq target has no static CAF cell row"
    _ -> Left "stm write-seq target static CAF cell rows are ambiguous"
  valueSlot <- conStaticSlot "stm write-seq" req (swsValue shape)
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) (length spells) 0 1 0 0 False
      (writeOwner, writeName, writeDesc) = writeTVarTriple
      (applyOwner, applyName, applyDesc) = applyTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FCheckCast "ghcjvm.rts.TVar"
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt valueSlot
           , FArrayLoad
           , FInvokeStatic writeOwner writeName writeDesc
           , FLoadRef 1
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt cafSlot
           , FArrayLoad
           , FInvokeStatic applyOwner applyName applyDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (swsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkWritePlacement shape_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length (swsSpells shape_))) && mbArgReps row == Just (swsSpells shape_)
          && mbResultReps row == Just ["lifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "stm write-seq binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == swsSpells shape_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm write-seq body metadata disagrees with its tv-formal source closure")
        Nothing -> Left "stm write-seq binding placement lacks body metadata"

-- ------------------------------------------------------ write-then-value

-- | The @$wsuccessBody@-style write-then-value sibling: the same
-- reentrant @[tv, void]@ formals, the exact @writeTVar# (tv, lvl,
-- void#)@ scrutinee with empty result reps and the single binderless
-- @(##)@ alternative as the write-seq worker, but the continuation is
-- the VALUE @MkSolo# n@ (an inline literal con application) with
-- @type_reps ["int"]@ and NO @dead_end@ field. The written operand is
-- an independently chosen lifted con-static reference (never required
-- to be @I#@); the returned literal is the independently chosen
-- signed64 @MkSolo#@ payload. The tail writes the con-static slot,
-- stores the literal in @Fiber.w[0]@ and returns @Abi.RETURN@. Never
-- generalized by binder-name guessing; the existing write-seq
-- predicate is untouched.
data StmWriteValueShape = StmWriteValueShape
  { swvEntry :: LM.Identity
  , swvTv :: AstIdent
  , swvValue :: LM.Identity
  -- | The independently chosen returned payload: the inline @MkSolo#@
  -- literal as a full signed64 @Int@. The tail stores it in
  -- @Fiber.w[0]@ via @FLdcLong@ + @lastore@; no RTS static mints values.
  , swvPayload :: Integer
  -- | Formal spells derived from the source binders: the tv formal
  -- spelling plus @"void"@ for the erased token (the
  -- @ModuleProduce.formalArgReps@ rule for @[]@ reps). The declared
  -- formal arity is @length@ of this list, never a mirrored constant.
  , swvSpells :: [String]
  } deriving (Eq, Show)

-- | Recognize a write-then-value worker by its full inventory identity.
stmWriteValueShape :: AstDoc -> LM.Identity -> Bool
stmWriteValueShape doc wanted = either (const False) (const True) (sourceWriteValueShape doc wanted)

-- | Total recognition over 'stmWriteValueDiagnosis'.
stmWriteValueFacts :: AstDoc -> LM.Identity -> Maybe StmWriteValueShape
stmWriteValueFacts doc wanted = either (const Nothing) Just (sourceWriteValueShape doc wanted)

-- | Diagnose one identity against the write-then-value family.
stmWriteValueDiagnosis :: AstDoc -> LM.Identity -> Either String StmWriteValueShape
stmWriteValueDiagnosis = sourceWriteValueShape

sourceWriteValueShape :: AstDoc -> LM.Identity -> Either String StmWriteValueShape
sourceWriteValueShape doc wanted = do
  (_, tvB, valKey, payload) <- sourceWriteValueParts doc wanted
  tvSpell <- case binderReps tvB of
    [rep] -> Right (repSpelling rep)
    _ -> Left "stm write-value tv formal carries no single representation"
  Right (StmWriteValueShape wanted (binderIdent tvB) valKey payload [tvSpell, "void"])

-- | The unboxed-tuple value constructor (@MkSolo#@) carried by the
-- inline literal continuation.
mkSoloIdent :: AstIdent
mkSoloIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

-- | Validate the closed closure header and the full @writeTVar#@ case
-- spine, returning the entry binder, the tv formal, the con-static
-- value key and the independent signed64 literal payload. The header
-- is the value/worker dual of 'sourceWriteParts': @type_reps ["int"]@
-- with the @dead_end@ field ABSENT (a value worker returns normally).
-- The written operand is an independently chosen lifted con-static
-- reference (its constructor is never constrained); the continuation
-- is the exact inline @MkSolo# n@ literal carrying the independently
-- chosen signed64 result.
sourceWriteValueParts :: AstDoc -> LM.Identity -> Either String (AstBinder, AstBinder, LM.Identity, Integer)
sourceWriteValueParts doc wanted = do
  checkTopIdentity "stm write-value" doc wanted
  (binder, rhs) <- singletonClosure "stm write-value" doc wanted
  case rhs of
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left "stm write-value entry is not a closed value-returning reentrant closure")
      unless (null free)
        (Left "stm write-value entry closes over free variables")
      (tvB, voidB) <- case args of
        [first, second]
          | validUnliftedLocal first && validVoidBinder second -> Right (first, second)
        _ -> Left "stm write-value formals are not one unlifted tv plus one erased void token"
      unless (typeReps == Just [AstRep "int"])
        (Left "stm write-value result is not int")
      unless (deadEnd == Nothing)
        (Left "stm write-value entry carries a dead-end marker")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm write-value source entry is not a lifted function closure")
      case body of
        AstCase scrut caseBinder (MultiAlt 0) [alt] -> do
          unless (validVoidBinder caseBinder)
            (Left "stm write-value case binder is not an erased void token")
          valKey <- case scrut of
            AstOp (PrimOp "writeTVar#") [AstVar tvVar, AstVar valVar, AstVar tokVar] [] Nothing -> do
              unless (tvVar == binderIdent tvB)
                (Left "stm write-value operation does not write its own tv formal")
              key <- case bindingIdentity valVar of
                Just key -> Right key
                Nothing -> Left "stm write-value value is not a top-level binding"
              unless (isConStatic doc valVar)
                (Left "stm write-value value is not a top-level con-static binding")
              unless (isVoidToken (binderIdent voidB) tokVar)
                (Left "stm write-value state token is not the void token")
              Right key
            AstOp (PrimOp "writeTVar#") _ _ _ ->
              Left "stm write-value scrutinee is not the exact direct primop shape"
            AstOp (PrimOp name) _ _ _ ->
              Left ("stm write-value scrutinee is not the writeTVar# primop: " ++ name)
            _ -> Left "stm write-value scrutinee is not the exact direct primop shape"
          payload <- case alt of
            AstAlt (DataAlt conIdent) [] cont_
              | conIdent == unitConIdent -> valuePayload cont_
            AstAlt (DataAlt _) [] _ ->
              Left "stm write-value alternative is not the single empty (##) unit alternative"
            AstAlt (DataAlt _) (_ : _) _ ->
              Left "stm write-value unit alternative carries binders"
            _ -> Left "stm write-value alternative is not the single empty (##) unit alternative"
          Right (binder, tvB, valKey, payload)
        _ -> Left "stm write-value body is not the writeTVar# unit case"
    _ -> Left "stm write-value entry is not a closure"

-- | Prove the continuation is the exact inline @MkSolo# n@ literal
-- carrying the independently chosen signed64 result. The tail stores
-- this literal in @Fiber.w[0]@ via @FLdcLong@ + @lastore@: only
-- already-admitted ops, no invented value allocator.
valuePayload :: AstExpr -> Either String Integer
valuePayload (AstCon solo [AstLitArg (NumberLiteral "int" text)] [])
  | solo == mkSoloIdent = case readMaybe text of
      Just n | n >= -9223372036854775808 && n <= 9223372036854775807 -> Right n
      _ -> Left "stm write-value value literal is not a signed64 number literal"
valuePayload (AstCon solo _ _)
  | solo == mkSoloIdent =
      Left "stm write-value value literal is not a signed64 number literal"
valuePayload _ = Left "stm write-value continuation is not the exact literal MkSolo# value"

-- | Re-derive the exact source closure and all request placement metadata,
-- then emit its complete value method: the @TVar@ bank read, the
-- exact @Stm.writeTVar@ effect through the module @statics@ window,
-- then the independent signed64 literal stored as the word result in
-- @Fiber.w[0]@ with the dispatcher status @Abi.RETURN@ (2) returned.
-- All generated @(Fiber)I@ methods return dispatcher statuses, never
-- Haskell values. The tail never loads a body @Info@ or sets
-- @Fiber.next@ directly and pushes no frames, so no explicit reserve
-- precedes it. The descriptor stays @(Lghcjvm/rts/Fiber;)I@: the word
-- result rides @w[0]@ while the status is the @int@ answer, whose
-- boxing belongs to the calling wrapper.
--
-- ADR 0018 counts every post-unarise formal, including the erased
-- @VOID@ token: the declared formal arity is 2 (@[tvRep, void]@) while
-- the incoming physical lanes stay 0W1R (only the @TVar@ rides @r[0]@),
-- distinct from the outgoing 1W0R word result, so a REF-only
-- application stays a PAP at any conforming @Apply@ caller.
lowerStmWriteValueMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmWriteValueMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm write-value request module differs from its source document")
  checkHashes "stm write-value" req
  checkPlacementCounts "stm write-value" req alt
  shape <- stmWriteValueDiagnosis doc (rbaIdent alt)
  let spells = swvSpells shape
  label <- checkLabelIndex "stm write-value" alt
  unless (rbaKind alt == Function && rbaArity alt == length spells
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["int"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "stm write-value body alternative disagrees with the source contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == swvEntry shape] of
    [binding] -> Right binding
    [] -> Left "stm write-value request has no binding placement row"
    _ -> Left "stm write-value request has duplicate binding placement rows"
  checkWriteValuePlacement shape alt row
  valueSlot <- conStaticSlot "stm write-value" req (swvValue shape)
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) (length spells) 0 1 0 0 False
      (writeOwner, writeName, writeDesc) = writeTVarTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FCheckCast "ghcjvm.rts.TVar"
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt valueSlot
           , FArrayLoad
           , FInvokeStatic writeOwner writeName writeDesc
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0
           , FLdcLong (swvPayload shape)
           , FArrayStoreLong
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (swvEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkWriteValuePlacement shape_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length (swvSpells shape_))) && mbArgReps row == Just (swvSpells shape_)
          && mbResultReps row == Just ["int"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "stm write-value binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == swvSpells shape_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm write-value body metadata disagrees with its tv-formal source closure")
        Nothing -> Left "stm write-value binding placement lacks body metadata"

-- ------------------------------------------------------------ raise CAF

data StmRaiseCafShape = StmRaiseCafShape
  { srcEntry :: LM.Identity
  , srcPayload :: LM.Identity
  } deriving (Eq, Show)

-- | Recognize a terminal raise CAF by its full inventory identity.
stmRaiseCafShape :: AstDoc -> LM.Identity -> Bool
stmRaiseCafShape doc wanted = either (const False) (const True) (sourceRaiseShape doc wanted)

-- | Total recognition over 'stmRaiseCafDiagnosis'.
stmRaiseCafFacts :: AstDoc -> LM.Identity -> Maybe StmRaiseCafShape
stmRaiseCafFacts doc wanted = either (const Nothing) Just (sourceRaiseShape doc wanted)

-- | Diagnose one identity against the raise-CAF family.
stmRaiseCafDiagnosis :: AstDoc -> LM.Identity -> Either String StmRaiseCafShape
stmRaiseCafDiagnosis = sourceRaiseShape

sourceRaiseShape :: AstDoc -> LM.Identity -> Either String StmRaiseCafShape
sourceRaiseShape doc wanted = do
  checkTopIdentity "stm raise-caf" doc wanted
  (binder, rhs) <- singletonClosure "stm raise-caf" doc wanted
  case rhs of
    AstClosure update ccs free args body typeReps deadEnd -> do
      unless (update == "updatable")
        (Left "stm raise-caf entry is not a closed updatable CAF closure")
      unless (ccs == "caf")
        (Left "stm raise-caf entry does not carry caf cost-centre")
      unless (null free)
        (Left "stm raise-caf entry closes over free variables")
      unless (null args)
        (Left "stm raise-caf formal list is not empty")
      unless (typeReps == Just [AstRep "lifted"])
        (Left "stm raise-caf result is not lifted")
      unless (deadEnd == Nothing || deadEnd == Just True)
        (Left "stm raise-caf dead-end marker is refuted")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm raise-caf source entry is not a lifted function closure")
      case body of
        AstOp (PrimOp "raise#") [AstVar payVar] [AstRep "lifted"] Nothing -> do
          key <- case bindingIdentity payVar of
            Just key -> Right key
            Nothing -> Left "stm raise-caf payload is not a top-level binding"
          unless (isConStatic doc payVar)
            (Left "stm raise-caf payload is not a top-level con-static binding")
          Right (StmRaiseCafShape wanted key)
        AstOp (PrimOp "raise#") _ _ _ ->
          Left "stm raise-caf body is not the exact direct raise shape"
        AstOp (PrimOp name) _ _ _ ->
          Left ("stm raise-caf body is not the terminal raise# primop: " ++ name)
        _ -> Left "stm raise-caf body is not a direct primop"
    _ -> Left "stm raise-caf entry is not a closure"

-- | Re-derive the exact source CAF and all request placement metadata,
-- then emit its complete terminal method: load the fiber, load the
-- con-static payload from the module @statics@ window, invoke the exact
-- @RaiseOps.raise@ bridge, return the status. The method declares a
-- THUNK info with formal arity 0: the writer builds the canonical
-- Loader-registered CAF cell from it (declared-THUNK requirement), so
-- every reference ENTERs the cell through @Thunk.enter@ (UPDATE,
-- blackhole, exception-sharing) and no caller jumps at the body Info.
-- The body raises and never returns, so there is no value to share;
-- the sharing that matters is the single cell identity.
lowerStmRaiseCafMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmRaiseCafMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm raise-caf request module differs from its source document")
  checkHashes "stm raise-caf" req
  checkPlacementCounts "stm raise-caf" req alt
  shape <- stmRaiseCafDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex "stm raise-caf" alt
  unless (rbaKind alt == Thunk && rbaArity alt == 0
      && null (rbaArgSpells alt)
      && rbaResultReps alt == ["lifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "stm raise-caf body alternative disagrees with the source contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == srcEntry shape] of
    [binding] -> Right binding
    [] -> Left "stm raise-caf request has no binding placement row"
    _ -> Left "stm raise-caf request has duplicate binding placement rows"
  checkRaisePlacement alt row
  payloadSlot <- conStaticSlot "stm raise-caf" req (srcPayload shape)
  let owner = ownerOf doc
      info = MethodInfo label Thunk ("b" ++ show label) 0 0 0 0 0 False
      (raiseOwner, raiseName, raiseDesc) = raiseTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt payloadSlot
           , FArrayLoad
           , FInvokeStatic raiseOwner raiseName raiseDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (srcEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkRaisePlacement alt_ row = do
      unless (mbKind row == LM.KindCaf && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Nothing && mbArgReps row == Nothing
          && mbResultReps row == Just ["lifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "stm raise-caf binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && null (biFormals metadata)
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm raise-caf body metadata disagrees with its nullary source closure")
        Nothing -> Left "stm raise-caf binding placement lacks body metadata"

-- ----------------------------------------------------------------- retry

data StmRetryShape = StmRetryShape
  { sreEntry :: LM.Identity
  -- | Formal spells derived from the source binder: exactly one erased
  -- @VOID@ formal, so @["void"]@ (the @ModuleProduce.formalArgReps@
  -- rule for @[]@ reps). The declared formal arity is @length@ of this
  -- list, never a mirrored constant.
  , srsSpells :: [String]
  } deriving (Eq, Show)

-- | Recognize a terminal retry worker by its full inventory identity.
stmRetryShape :: AstDoc -> LM.Identity -> Bool
stmRetryShape doc wanted = either (const False) (const True) (sourceRetryShape doc wanted)

-- | Total recognition over 'stmRetryDiagnosis'.
stmRetryFacts :: AstDoc -> LM.Identity -> Maybe StmRetryShape
stmRetryFacts doc wanted = either (const Nothing) Just (sourceRetryShape doc wanted)

-- | Diagnose one identity against the retry family.
stmRetryDiagnosis :: AstDoc -> LM.Identity -> Either String StmRetryShape
stmRetryDiagnosis = sourceRetryShape

sourceRetryShape :: AstDoc -> LM.Identity -> Either String StmRetryShape
sourceRetryShape doc wanted = do
  checkTopIdentity "stm retry" doc wanted
  (binder, rhs) <- singletonClosure "stm retry" doc wanted
  case rhs of
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left "stm retry entry is not a closed dead-end reentrant closure")
      unless (null free)
        (Left "stm retry entry closes over free variables")
      voidB <- case args of
        [formal] | validVoidBinder formal -> Right formal
        _ -> Left "stm retry formals are not one erased void token"
      unless (typeReps == Just [AstRep "lifted"])
        (Left "stm retry result is not lifted")
      unless (deadEnd == Just True)
        (Left "stm retry entry lacks the proven dead-end marker")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm retry source entry is not a lifted function closure")
      case body of
        AstOp (PrimOp "retry#") [AstVar tokVar] [AstRep "lifted"] Nothing -> do
          unless (isVoidToken (binderIdent voidB) tokVar)
            (Left "stm retry operand is not the void token")
          Right (StmRetryShape wanted ["void"])
        AstOp (PrimOp "retry#") _ _ _ ->
          Left "stm retry body is not the exact direct retry shape"
        AstOp (PrimOp name) _ _ _ ->
          Left ("stm retry body is not the retry# primop: " ++ name)
        _ -> Left "stm retry body is not a direct primop"
    _ -> Left "stm retry entry is not a closure"

-- | Re-derive the exact source closure and all request placement metadata,
-- then emit its complete terminal method: load the fiber and invoke the
-- exact @Stm.retry@ bridge, returning the status. ADR 0018 counts the
-- erased @VOID@ formal: the declared formal arity is 1 (@[void]@) while
-- the physical lanes stay 0W0R (nothing is banked).
lowerStmRetryMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmRetryMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm retry request module differs from its source document")
  checkHashes "stm retry" req
  checkPlacementCounts "stm retry" req alt
  shape <- stmRetryDiagnosis doc (rbaIdent alt)
  let spells = srsSpells shape
  label <- checkLabelIndex "stm retry" alt
  unless (rbaKind alt == Function && rbaArity alt == length spells
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["lifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "stm retry body alternative disagrees with the source contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == sreEntry shape] of
    [binding] -> Right binding
    [] -> Left "stm retry request has no binding placement row"
    _ -> Left "stm retry request has duplicate binding placement rows"
  checkRetryPlacement shape alt row
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) (length spells) 0 0 0 0 False
      (retryOwner, retryName, retryDesc) = retryTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FInvokeStatic retryOwner retryName retryDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (sreEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkRetryPlacement shape_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length (srsSpells shape_))) && mbArgReps row == Just (srsSpells shape_)
          && mbResultReps row == Just ["lifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "stm retry binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == srsSpells shape_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm retry body metadata disagrees with its nullary source closure")
        Nothing -> Left "stm retry binding placement lacks body metadata"

-- ------------------------------------------------------------------- join

-- | Assembly re-derivation: re-lower the bound entry through the matching
-- family lowering and demand exact method equality, so a caller-supplied
-- method can never slip in uncompared.
checkStmSeqJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmSeqJoin doc req alt supplied = do
  fresh <- case (lowerStmWriteTailMethod doc req alt, lowerStmWriteValueMethod doc req alt, lowerStmRaiseCafMethod doc req alt, lowerStmRetryMethod doc req alt) of
    (Right method, _, _, _) -> Right method
    (_, Right method, _, _) -> Right method
    (_, _, Right method, _) -> Right method
    (_, _, _, Right method) -> Right method
    (Left _, Left _, Left _, Left _) -> Left "stm-seq supplied alternative matches no closed terminal-worker family"
  unless (fresh == supplied)
    (Left "stm-seq supplied method disagrees with the re-derived method")
