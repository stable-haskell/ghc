-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for a closed updatable CAF that applies one
-- imported lifted value to a single machine-word literal, observes the
-- word result, and boxes it into a single-word @I#@ constructor.
--
-- The caller family the legacy two-formal pair guard cannot carry: the
-- caller is a nullary updatable CAF (not a reentrant two-formal
-- function), and the callee is declared @LF absent@ with arity 0 and
-- lifted representation in the caller document. Those LF facts describe
-- the binding value, never a one-word function signature, so no
-- callable arity is guessed from them: the generic 'applyValueCallee'
-- value proof plus the generic @Apply.applyWord@ runtime transfer
-- resolve the actual function or PAP at runtime.
--
-- The entry pushes one explicit word-result return point, then applies
-- the callee value to the source-derived literal through
-- @Apply.applyWord@. The resume reads @Fiber.w[0]@, allocates the
-- source-proven @I#@ cell with the exact 16-byte charge after success,
-- roots it in @Fiber.r[0]@, and returns status 1 through the CAF
-- update. Every identity, label, constructor, tag, field layout and
-- literal bit pattern is re-derived from the bound source document;
-- nothing is guessed from emitted @bN@ labels or hardcoded from
-- observed program output.
module ModuleBoxedWordCall
  ( BoxedWordCallSource (..)
  , analyzeBoxedWordCall
  , boxedWordCallShape
  , boxedWordCallResumeInfos
  , lowerBoxedWordCallMethods
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (applyValueCallee, staticWordLiteral)
import ModuleRequest

-- | Source facts for one closed updatable CAF whose only dynamic
-- suspension is an imported lifted value applied to one word literal.
-- Binder spellings are retained as evidence, never used to find the
-- entry or select a representation.
data BoxedWordCallSource = BoxedWordCallSource
  { bwcEntry :: LM.Identity
  , bwcCallee :: LM.Identity
  , bwcLiteralBits :: Integer
  , bwcResultBinder :: AstIdent
  , bwcConstructor :: LM.Identity
  , bwcConstructorTag :: Int
  } deriving (Eq, Show)

-- | The exact source @I#@ constructor identity: the one-word boxed-Int
-- constructor of @GHC.Internal.Types@, unnumbered, parentless.
iHashIdent :: AstIdent
iHashIdent = AstIdent ConstructorEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

-- | The exact source @Int@ tycon identity.
intTyconIdent :: AstIdent
intTyconIdent = AstIdent TyconEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

lifted, intRep :: AstRep
lifted = AstRep "lifted"
intRep = AstRep "int"

-- | An owned top-level value identity of the bound document: full
-- unit and module, @v@ namespace, ordinals admitted (the observed
-- caller carries ordinal 0; ordinals are never erased here, unlike
-- the legacy pair guard).
owned :: AstDoc -> LM.Identity -> Bool
owned doc ident =
  LM.identEntity ident == "binding"
    && LM.identUnit ident == astUnit doc
    && LM.identModule ident == astModule doc
    && LM.identNs ident == "v"

-- | A method-local word binder identity: unqualified, namespaced @v@,
-- bounded name, canonical non-negative ordinal.
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
  not (null name) && ordinal >= 0 && ordinal <= 2147483647
validLocal _ = False

toBindingIdentity :: AstIdent -> Maybe LM.Identity
toBindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit), not (null modul), not (null name)
  , maybe True (\n -> n >= 0 && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
toBindingIdentity _ = Nothing

uniqueTop :: AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
uniqueTop doc ident = case
  [(binder, rhs) | AstBindGroup _ binds <- astItems doc, AstBind binder rhs <- binds
    , toBindingIdentity (binderIdent binder) == Just ident] of
  [one] -> Right one
  [] -> Left "boxed word call entry is missing from the source document"
  _ -> Left "boxed word call entry is not unique in the source document"

-- | Prove the source @I#@ declaration following the established
-- 'ModuleIntConstructorLetLower' protocol: collect ALL rows carrying
-- the exact @I#@ identity first (never pre-filtering by tycon, so a
-- conflicting duplicate with the wrong tycon cannot hide), then
-- require exactly one row with the correct @Int@ tycon, tag 1, arity
-- 1 and one @int@ field, plus a unique @Int@ tycon row binding @I#@
-- to tag 1. Anything else — missing, duplicated, conflicting, or
-- misshapen — refuses.
checkIntConstructor :: AstDoc -> Either String Int
checkIntConstructor doc = do
  sourceTag <- case
    [(tycon_, tag, arity, layout)
      | AstConstructor ident_ tycon_ tag arity layout <- astConstructors doc
      , ident_ == iHashIdent] of
    [(tycon_, tag, arity, FieldReps [rep])]
      | tycon_ == intTyconIdent && tag == 1 && arity == 1 && rep == intRep ->
          Right tag
    [] -> Left "boxed word call source lacks the unique I# constructor with one INT field"
    _ -> Left "boxed word call I# source declaration is duplicated or incompatible"
  let tyconRows = [(tags, lookup iHashIdent tags)
        | AstTycon ident_ tags <- astTycons doc, ident_ == intTyconIdent]
  unless (tyconRows == [([(iHashIdent, sourceTag)], Just sourceTag)])
    (Left "boxed word call Int tycon does not uniquely bind I# tag 1")
  pure (fromInteger sourceTag)

-- | Analyze one owned binding for the exact imported word-call shape:
-- a closed updatable CAF with no formals and a lifted result whose
-- body cases one external word application on @PrimAlt Int@ with a
-- single @DEFAULT@ alternative boxing the result binder into the
-- source @I#@ constructor.
analyzeBoxedWordCall :: AstDoc -> LM.Identity -> Either String BoxedWordCallSource
analyzeBoxedWordCall doc wanted = do
  unless (owned doc wanted)
    (Left "boxed word call entry identity is outside the source module")
  (entryBinder, rhs) <- uniqueTop doc wanted
  -- No export gate: the observed caller is a private SAT binder
  -- (@exported false@), and export status carries no lowering
  -- semantics. Identity, closure, body, callee and constructor proofs
  -- below are the substance; the FMA caller lane likewise admits
  -- without an export claim.
  unless (binderReps entryBinder == [lifted])
    (Left "boxed word call entry is not a lifted value")
  body <- case rhs of
    AstClosure "updatable" ccs [] [] expression (Just [rep]) dead
      | rep == lifted && dead /= Just True && ccs `elem` ["caf", "current", "dont-care"] ->
          Right expression
    _ -> Left "boxed word call entry is not a closed updatable CAF with a lifted result"
  (fun, lit, resultBinder, con) <- case body of
    AstCase (AstApp target [AstLitArg literal]) binder (PrimAlt rep)
      [AstAlt DefaultAlt [] (AstCon constructor [AstVar _] _)]
        | rep == intRep -> Right (target, literal, binder, constructor)
        -- The field use is agreed below; the pattern only shapes it.
        | otherwise -> Left "boxed word call case does not prove an Int result lane"
    _ -> Left "boxed word call body is outside the external word-call/Int-case/DEFAULT shape"
  unless (binderReps resultBinder == [intRep] && validLocal (binderIdent resultBinder))
    (Left "boxed word call result binder is not a method-local Int binder")
  case body of
    AstCase _ _ _ [AstAlt DefaultAlt [] (AstCon _ [AstVar used] _)] ->
      unless (used == binderIdent resultBinder)
        (Left "boxed word call I# field is not the case result binder")
    _ -> Left "boxed word call body is outside the external word-call/Int-case/DEFAULT shape"
  unless (con == iHashIdent)
    (Left "boxed word call continuation is not the source I# constructor")
  bits <- either (Left . ("boxed word call literal: " ++)) Right (staticWordLiteral lit)
  callee <- maybe (Left "boxed word call callee lacks a full source identity") Right
    (toBindingIdentity fun)
  unless (not (owned doc callee))
    (Left "boxed word call callee is an owned binding; only imported values take this lane")
  case [row | row@(AstExternal ident _ _ _ _ _) <- astExternals doc, ident == fun] of
    [AstExternal _ _ _ _ (Just [rep]) dead]
      | rep == lifted && dead /= Just True -> Right ()
    [_] -> Left "boxed word call callee is not a live lifted external value"
    _ -> Left "boxed word call callee lacks a unique external declaration"
  unless (applyValueCallee doc fun 1)
    (Left "boxed word call callee lacks the generic lifted value proof")
  tag <- checkIntConstructor doc
  pure (BoxedWordCallSource wanted callee bits (binderIdent resultBinder)
    (LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing) tag)

-- | Routing-only shape test, never a lowering claim.
boxedWordCallShape :: AstDoc -> LM.Identity -> Bool
boxedWordCallShape doc ident = either (const False) (const True) (analyzeBoxedWordCall doc ident)

-- | The source-owned return-point descriptor for one entry label: one
-- incoming word, no refs, no saved lanes. Consumers compare placement
-- claims to this exact descriptor before using the tables.
boxedWordCallResumeInfos :: Integer -> [MethodInfo]
boxedWordCallResumeInfos entry =
  [MethodInfo (fromInteger (entry + 1)) ReturnPoint ("b" ++ show (entry + 1)) 1 1 0 0 0 False]

-- | Lower the entry plus its word-result resume. The entry reserves
-- one REF frame, publishes the explicit return point, and transfers
-- through the generic @Apply.applyWord@ with the source-derived
-- literal bits; the Apply status is returned immediately. The resume
-- discards its return Info, reads the result word from @Fiber.w[0]@,
-- allocates the source-proven @I#@ cell with the exact 16-byte charge
-- after success, roots it in @Fiber.r[0]@, and returns status 1
-- through the CAF update.
lowerBoxedWordCallMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerBoxedWordCallMethods doc req alt = do
  ident <- case alt of
    RefCaseBodyAlt{} -> Right (rbaIdent alt)
    _ -> Left "boxed word call lowering requires one source CAF return-point claim"
  source <- analyzeBoxedWordCall doc ident
  let entry = rbaLabel alt
      resume = entry + 1
      owner = "hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc)
      descriptor = "(Lghcjvm/rts/Fiber;)I"
      refs = [bwcCallee source]
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "boxed word call request identity differs from the source document")
  unless (entry >= 0 && entry <= 2147483646
      && rbaInfoIndex alt == fromInteger entry
      && rbaKind alt == Thunk && rbaArity alt == 0
      && null (rbaArgSpells alt) && rbaResultReps alt == ["lifted"]
      && null (rbaCaptures alt) && rbaRefs alt == refs
      && bodyAltResumes alt == [CaseWordResultResume resume 0 0 1])
    (Left "boxed word call alternative disagrees with source/result placement")
  binding <- case [row | row <- mrBindings req, mbId row == ident] of
    [row] -> Right row
    _ -> Left "boxed word call CAF binding placement missing or ambiguous"
  unless (mbKind binding == LM.KindCaf && mbLabel binding == Just entry
      && mbArity binding == Nothing && mbArgReps binding == Nothing
      && mbResultReps binding == Nothing && mbBody binding == Nothing
      && mbRefs binding == refs
      && mbInfo binding == Just (BodyInfo ("b" ++ show entry ++ ".info") [] [] (Just ident)))
    (Left "boxed word call CAF binding metadata disagrees with source")
  calleeSlot <- case
    [(slot, LM.staticEntryKind row) | (slot, row) <- zip [0..] (mrStatics req)
      , LM.staticEntryId row == bwcCallee source] of
    [(slot, "closure")] -> Right slot
    [(_, kind)] -> Left ("boxed word call callee static kind disagrees with source: " ++ kind)
    [] -> Left "boxed word call callee has no proven closure static row"
    _ -> Left "boxed word call callee static rows are ambiguous"
  ctorIndex <- case
    [(index, LM.ctorTag row, LM.ctorFieldReps row)
      | (index, row) <- zip [0..] (mrConstructors req)
      , LM.ctorId row == bwcConstructor source] of
    [(index, tag, ["int"])] | tag == bwcConstructorTag source -> Right index
    [_] -> Left "boxed word call request I# descriptor differs from the source layout"
    [] -> Left "boxed word call request lacks the source I# descriptor"
    _ -> Left "boxed word call request I# descriptor is ambiguous"
  let entryInfo = MethodInfo (fromInteger entry) Thunk (labelName entry) 0 0 0 0 0 False
      resumeInfo = MethodInfo (fromInteger resume) ReturnPoint (labelName resume)
        1 1 0 0 0 False
      entryCode = [FLabel (labelName entry)]
        ++ reserve "reserve" 0 1 "bwc_entry_reserved"
        ++ [FLoadRef 1] ++ infoRef owner resume
        ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1]
        ++ staticRef owner calleeSlot
        ++ [FLdcLong (bwcLiteralBits source)
           , FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
               "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
           , FIReturn]
      resumeCode = [FLabel (labelName resume)]
        ++ reserve "reserveCurrentSegment" 0 0 "bwc_resume_reserved"
        ++ [FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
           , FLoadRef 1, FGetField fiber "w" "[J", FLdcInt 0, FArrayLoadLong
           , FStoreWord 2
           , FNew "ghcjvm.rts.Con$W1", FDup
           , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
           , FLdcInt ctorIndex, FArrayLoad
           , FLoadWord 2
           , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
           , FLoadRef 1, FLdcLong 16
           , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
               "(Lghcjvm/rts/Fiber;J)V"
           , FStoreRef 4
           , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;"
           , FLdcInt 0, FLoadRef 4, FArrayStore
           , FLdcInt 1, FIReturn]
      method label maxLocals metadata code = FinishedMethod ident owner (labelName label)
        descriptor (mrDocHash req) (mrSrcHash req) maxLocals [metadata] code
      emitted = [method entry 2 entryInfo entryCode, method resume 5 resumeInfo resumeCode]
  -- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
  -- note. The emitted-name uniqueness check rides a 'Set.size' probe
  -- (@O(N log N)@, same verdict as the old @nub@ scan).
  unless (Set.size (Set.fromList (map fmName emitted)) == length emitted)
    (Left "boxed word call emitted method names disagree with placement")
  pure emitted
  where
    slash '.' = '/'
    slash c = c
    labelName label = "b" ++ show label

fiber :: String
fiber = "ghcjvm.rts.Fiber"

reserve :: String -> Int -> Int -> String -> [FinishedOp]
reserve helper wordCount refCount continuation =
  [FLoadRef 1, FLdcInt wordCount, FLdcInt refCount
  , FInvokeVirtual fiber helper "(II)Z", FIfNe continuation
  , FLoadRef 1, FInvokeVirtual fiber "reserveFailed" "()I", FIReturn
  , FLabel continuation]

infoRef :: String -> Integer -> [FinishedOp]
infoRef owner label =
  [FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt (fromInteger label), FArrayLoad]

staticRef :: String -> Int -> [FinishedOp]
staticRef owner slot =
  [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]
