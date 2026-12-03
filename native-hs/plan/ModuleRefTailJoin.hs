-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Coordinator-owned routing probe and assembly join for the closed
-- REF\/VOID tail-body lane (GOAL29 decision d911): derive an explicit
-- AST-derived body alternative before scalar selection, build the
-- authoritative lowering context from the validated produced request
-- and source AST, lower through 'ModuleRefTailLower' and classify the
-- verdict.
--
-- The probe ('refBodyShape') is a routing-only shape test, never a
-- lowering decision: it claims exactly single, non-recursive closures
-- whose body is a direct application and whose caller shape the scalar
-- pipeline cannot carry (reentrant closures with VOID-only formals,
-- which never pass the word-bank selection, and nullary updatable
-- closures, which never bridge the pair path with a single block).
-- Scalar selection keeps every other binding bit-for-bit, so the probe
-- cannot steal a scalar success (no scalar lane lowers a
-- direct-application body) and cannot widen admission (the helper
-- remains the sole arbiter and agrees every derived fact against the
-- validated AST before minting a method).
--
-- Once engaged, the context is derived, never invented:
--
-- * imports ride as full 'LinkMetadata.Import' rows in validated
--   request order; the validated imports-table position (matching the
--   generic @ImportTarget@ resolution rule) is the dispatch index into
--   the runtime @imports[]@ array, never into @infos[]@;
-- * statics ride in validated request order; every row is agreed
--   against the source document first ('agreeStaticKinds': @addr@
--   rows are string items, @caf@ rows are updatable @caf@ nullary
--   closures, @static@ rows are constructor statics, and unpinned
--   kind strings contradict; imported values require matching nullary
--   lifted external declarations), then static kinds map the agreed rows
--   (@addr@ raw address bytes, @caf@ CAF cells, @static@ constructor
--   statics; anything else rides along quoted, never admitted) and a
--   forged @addr@-as-@caf@ row refuses at the helper's lifted-value
--   gate under its own reported kind, never relabelled here;
-- * declarations carry one entry per single-method placed binding with
--   the placed identity, kind, formal arity and infos-table index
--   under the placement label; the helper agrees every one of these
--   against the validated AST, so a stale placement refuses instead
--   of emitting a half-pinned method.
--
-- A direct tail callee that is placed but rides another lowering path
-- (pair or multi-method entries carry no single-method declaration)
-- is a cross-lane shape the REF lane cannot dispatch: it pre-declines
-- here as a scope decline with the callee named, instead of reaching
-- the helper's uncovered-declaration refusal. Owned-function operands
-- without a declaration already decline inside the helper (they fall
-- through to the statics-slot refusal), so only the direct callee
-- needs this coordinator pre-check. A callee with no placement at all
-- reaches the helper, whose no-declaration refusal the taxonomy keeps
-- a join contradiction: a reference escaping the placed inventory
-- contradicts the bound request itself.
--
-- Nothing is read from scalar 'PlanModel' plans: physical arity and
-- representations come from the validated AST, method labels\/Infos
-- from the authoritative placement declarations, and imports\/statics
-- positions plus static-value kinds from the request tables. Hashes
-- arrive as parameters and are never computed here.
--
-- Verdict taxonomy ('classifyRefJoin') mirrors the existing request
-- backend: helper scope declines (unsupported shapes) stay scope
-- declines, while context and agreement contradictions (a malformed
-- derived context, a declaration the document contradicts, a stale
-- placement) refuse as join contradictions. The exact worker messages
-- each class covers are pinned beside 'classifyRefJoin' and in the
-- join check.
module ModuleRefTailJoin
  ( RefBodyShape (..)
  , RefJoinRefusal (..)
  , refBodyShape
  , refTailAttempt
  , refAdaptEntry
  , refEngage
  , refDeclFor
  , refBuildContext
  , agreeStaticKinds
  , staticKindFor
  , classifyRefJoin
  , classifyRefForward
  , refForwardAttempt
  , refForwardLower
  , refForwardTailAttempt
  , mainAttempt
  , mainJoinContext
  , mainExtraDecls
  ) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedMethod, InfoKind (..), MethodInfo (..))
import ModuleRequest
  ( ModuleRequest (..)
  , RefBodyAlt (..)
  )
import Jstg.Ast
  ( AstBinder (..)
  , AstBind (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (AstExternal)
  , AstIdent (..)
  , AstItem (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  , astExternals
  , repSpelling
  )
import ModuleRefCaseLower (caseMethodInfos)
import ModuleApplyTailLower (applyValueCallee, lowerApplyTailMethod)
import ModuleRefTailLower
  ( RefContext (..)
  , RefForwardFacts (..)
  , RefInfoDecl (..)
  , RefStaticKind (..)
  , lowerRefForwardMethod
  , lowerRefTailMethod
  , refForwardDiagnosis
  , refForwardShape
  )
import ModuleStmMainLower
  ( MainBindingKind (..)
  , MainContTail (..)
  , MainMain1Proof (..)
  , MainMain1Tail (..)
  , MainRunContProof (..)
  , MainWMainProof (..)
  , MainWMainTail (..)
  , classifyMainBinding
  , lowerMainBindingMethodWith
  , mainBindingItem
  , mainDriverResumeKey
  , mainMain1Proof
  , mainMain1ResumeKey
  , mainMain1Shape
  , mainPrintResumeKey
  , mainPrintThunkKey
  , mainResumeInnerKey
  , mainResumeOuterKey
  , mainRunContProof
  , mainRunContinuationShape
  , mainRunForwardShape
  , mainWMainProof
  , mainWMainShape
  , mainWRunImportShape
  )
import ModuleStmMainTables (mkMainTables)

-- | Routing-only shape facts for one closed REF\/VOID candidate: the
-- validated source item plus its caller kind and formal count. The
-- producer attaches the module-global label and link facts; lowering
-- and assembly re-derive the method from the same triple and compare.
data RefBodyShape = RefBodyShape
  { rbsItem :: AstItem
  , rbsKind :: InfoKind
  , rbsArity :: Int
  } deriving (Eq, Show)

-- | The join verdict for one engaged entry: a scope decline names a
-- shape outside the lane (the envelope keeps it a scope decline), a
-- join contradiction names a self-contradictory derivation (the
-- envelope refuses it as an invalid document).
data RefJoinRefusal
  = RefScopeDecline String
  | RefJoinContradiction String
  deriving (Eq, Show)

-- | Convert a document identity to its link-metadata key. Only
-- top-level values convert; anything else refuses so a mis-keyed
-- table can never silently resolve. This mirrors the helper's
-- conversion exactly; the helper re-verifies every key it resolves.
toStatic :: AstIdent -> Maybe LM.Identity
toStatic ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal
    | maybe True (\n -> n >= 0 && n <= 2147483647) ordinal ->
        Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
  _ -> Nothing

-- | Find the unique code item binding one top-level identity:
-- single or multi, recursive or not, but only binding groups. String
-- items have no code body and never engage the lane; use
-- 'findSourceItem' for source-kind agreement.
findItem :: AstDoc -> LM.Identity -> Maybe AstItem
findItem doc ident = case
  [ item
  | item@(AstBindGroup _ binds) <- astItems doc
  , AstBind binder _ <- binds
  , toStatic (binderIdent binder) == Just ident
  ] of
  [item] -> Just item
  _ -> Nothing

-- | Find the unique source item carrying one top-level identity:
-- binding groups and string items alike. Static rows name addresses,
-- CAFs and constructor statics, so 'agreeStaticKinds' must resolve
-- string items too; the unreachable-string-branch failure was a real
-- soundness hole (every genuine @addr@ static refused), not a
-- missing test.
findSourceItem :: AstDoc -> LM.Identity -> Maybe AstItem
findSourceItem doc ident = case
  [ item
  | item <- astItems doc
  , binder <- itemBinders item
  , toStatic (binderIdent binder) == Just ident
  ] of
  [item] -> Just item
  _ -> Nothing
  where
    itemBinders (AstBindGroup _ binds) = [binder | AstBind binder _ <- binds]
    itemBinders (AstString binder _) = [binder]

-- | The exact erased @VOID@ formal shape the helper admits. Any
-- deviation keeps the binding on the scalar path.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps exported) =
  ident == AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)
  && reps == []
  && exported == Nothing

-- Note [Floated top-level binders carry ordinals]
-- GHC's float-out pass lifts @where@-bound CAFs and thunks to
-- top-level JSTG bindings carrying the GHC unique as the identity
-- ordinal (upstream @arith001@'s @Main.r42#0@ is one: a nullary
-- updatable CAF @r42 = toRational d42@ floated from the @where@
-- group). The admission gate ('nativeUniqueAdmitted') already keys
-- these by full identity, and skeleton placement, the request chain
-- and every downstream comparison treat them as ordinary top-level
-- bindings. The REF tail\/forward lane gates below admit exactly the
-- ordinals the identity mapping carries (absent, or the non-negative
-- unique the reader bounds, never a nested parent), so a floated
-- direct-application thunk routes to its documented general lowering
-- ('refBodyShape': nullary updatable closures never bridge the pair
-- path with a single block) instead of falling into the pair bridge
-- and refusing the single-block placement there. Ordinals never merge
-- identities: @r42#0@ and @r42#1@ stay distinct full keys,
-- uniqueness is enforced once at admission, and the helper
-- ('ModuleRefTailLower') re-verifies every bound fact against the
-- same full identities before minting a method.
--
-- | Top-level binder gate mirroring the helper: an exported-present
-- lifted binding with a non-empty name in a non-empty module of this
-- document, with a floated-binder ordinal when the frontend floated
-- the binding. See Note [Floated top-level binders carry ordinals].
-- The helper re-verifies this before lowering.
checkTopBinder :: AstDoc -> AstBinder -> Maybe ()
checkTopBinder doc binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing ordinal
    | unit == astUnit doc
    , not (null modul)
    , not (null name)
    , validTopOrdinal ordinal
    , binderReps binder == [AstRep "lifted"]
    , binderExported binder /= Nothing -> Just ()
  _ -> Nothing

-- | Floated-binder ordinals stay in the identity range the admission
-- gate keys: absent for source-level names, otherwise the
-- non-negative GHC unique the reader bounds. Anything else keeps the
-- scalar path. See Note [Floated top-level binders carry ordinals].
validTopOrdinal :: Maybe Integer -> Bool
validTopOrdinal ordinal = maybe True (\n -> n >= 0 && n <= 2147483647) ordinal

-- | Routing probe: claim exactly the single, non-recursive closures
-- the scalar pipeline cannot carry. The binder must be a top-level
-- @v@-namespace value in this document with lifted representation
-- and a compiler-recorded exported flag; the closure must be a
-- reentrant formal-carrier (VOID-only formals, which never pass the
-- word-bank selection) or a nullary updatable thunk (which never
-- bridges the pair path with a single block); the body must be a
-- direct application. Every other binding yields 'Nothing' and keeps
-- the scalar path bit-for-bit: no scalar lane lowers a
-- direct-application body, so the probe cannot steal a success, and
-- the helper stays the sole lowering arbiter for everything the
-- probe claims.
refBodyShape :: AstDoc -> LM.Identity -> Maybe RefBodyShape
refBodyShape doc ident = case findItem doc ident of
  Just item@(AstBindGroup False [AstBind binder rhs]) -> do
    checkTopBinder doc binder
    (kind, arity) <- callerShape rhs
    pure (RefBodyShape item kind arity)
  _ -> Nothing
  where
    callerShape body = case body of
      AstClosure{ closureUpdate = update, closureArgs = args, closureBody = AstApp _ _ }
        | update == "reentrant", _ : _ <- args
        , all isVoidFormal args -> Just (Function, length args)
        | update == "updatable", [] <- args -> Just (Thunk, 0)
      _ -> Nothing

-- | Derive one single-method declaration from a placed entry: exactly
-- one info whose method name matches the placement label. Multi-info
-- entries (pair or multi-method placements) and mislabeled infos do
-- not engage; the caller keeps its own verdict for those.
refDeclFor :: LM.Identity -> Integer -> [MethodInfo] -> Maybe RefInfoDecl
refDeclFor ident labelNum infos = case infos of
  [info]
    | miName info == "b" ++ show labelNum ->
        Just (RefInfoDecl ident (miKind info) (miFormalArity info) (miIndex info) ("b" ++ show labelNum))
  _ -> Nothing

-- | Engage one placed entry: resolve the bound document item by
-- full-identity equality and derive its single-method declaration.
-- Engagement is identity plus placement shape only; body admission
-- stays with the helper, so a non-application single-method binding
-- engages and then scope-declines instead of silently leaving the
-- lane.
refEngage :: AstDoc -> LM.Identity -> Integer -> [MethodInfo] -> Maybe (AstItem, RefInfoDecl)
refEngage doc ident labelNum infos = do
  item <- findItem doc ident
  decl <- refDeclFor ident labelNum infos
  pure (item, decl)

-- | Map one producer static-kind row to the authoritative lane kind.
-- Only the three lifted-compatible established values admit a plain
-- reference bank; every other reported kind rides along quoted so
-- the refusal can name it, never silently admitted.
staticKindFor :: String -> RefStaticKind
staticKindFor "closure" = RefClosureValue
staticKindFor "addr" = RefAddressBytes
staticKindFor "caf" = RefCafCell
staticKindFor "static" = RefConValue
staticKindFor other = RefOtherStatic other

-- | Agree every static row with the bound source before building context.
-- Owned rows retain their item-kind checks. Imported CAF/constructor values
-- require a unique, nullary, lifted, non-dead-ending external declaration
-- of the matching lifecycle; callable Info imports are not value proofs.
-- Unpinned kinds and missing or contradictory declarations refuse.
agreeStaticKinds :: AstDoc -> [LM.Import] -> [LM.StaticEntry] -> Either RefJoinRefusal ()
agreeStaticKinds doc _imports = mapM_ agree
  where
    agree entry = case (LM.staticEntryKind entry, findSourceItem doc (LM.staticEntryId entry)) of
      ("closure", Nothing) | isDeclaredClosure (LM.staticEntryId entry) -> Right ()
      ("addr", Just (AstString _ _)) -> Right ()
      ("caf", Just (AstBindGroup _ [AstBind _ rhs])) | isCafClosure rhs -> Right ()
      ("caf", Nothing) | isDeclaredValue "thunk" (LM.staticEntryId entry) -> Right ()
      ("static", Just (AstBindGroup _ [AstBind _ AstConRhs{}])) -> Right ()
      ("static", Nothing) | isDeclaredValue "constructor" (LM.staticEntryId entry) -> Right ()
      (_, Nothing) -> Left (RefJoinContradiction
        ("request static row resolves to no unique bound item: "
          ++ LM.prettyIdentity (LM.staticEntryId entry)))
      (kind, Just _) -> Left (RefJoinContradiction
        ("request static kind disagrees with the source item: " ++ kind ++ " for "
          ++ LM.prettyIdentity (LM.staticEntryId entry)))
    isCafClosure AstClosure{ closureUpdate = update, closureCcs = ccs, closureArgs = args } =
      update == "updatable" && ccs == "caf" && null args
    isCafClosure _ = False
    isDeclaredClosure ident = case
      [ (fmap (map repSpelling) reps, deadEnd)
      | AstExternal ext _ _ _ reps deadEnd <- astExternals doc
      , toStatic ext == Just ident ] of
      [(Just ["lifted"], deadEnd)] -> LM.identOrd ident == Nothing && deadEnd /= Just True
      _ -> False
    -- Compare full identities and every role-bearing declaration field.
    isDeclaredValue lifecycle ident = case
      [ (arity, lf, fmap (map repSpelling) reps, deadEnd)
      | AstExternal ext arity lf _ reps deadEnd <- astExternals doc
      , toStatic ext == Just ident ] of
      [(0, lf, Just ["lifted"], deadEnd)] -> lf == lifecycle && deadEnd /= Just True
      _ -> False

-- | Build the authoritative lowering context from validated request
-- tables (request order preserved) and placement-derived
-- declarations: full import rows ride 'rcImportDecls', and
-- 'rcImportInfos' carries each import's imports-table order position
-- (the coordinator resolves import targets to order positions, as
-- 'resolveWrapperTargets' proves, so the helper agrees each row
-- against that position). Validation happens at lowering time
-- inside the helper; a malformed derived context refuses there and
-- classifies as a join contradiction.
refBuildContext :: [LM.Import] -> [LM.StaticEntry] -> [RefInfoDecl] -> RefContext
refBuildContext imports statics decls = RefContext
  (map LM.importId imports)
  (map LM.staticEntryId statics)
  [(LM.staticEntryId entry, staticKindFor (LM.staticEntryKind entry)) | entry <- statics]
  decls
  imports
  [(LM.importId imp, n) | (n, imp) <- zip [0 :: Int ..] imports]

-- | An owned global of this document: a top-level @v@-namespace
-- binding identity in exactly this unit and module. A floated-binder
-- ordinal is admitted when the frontend floated the binding; nested
-- parents stay excluded.
-- See Note [Floated top-level binders carry ordinals].
-- This mirrors the helper's ownership gate; the helper re-verifies it
-- before resolving any callee.
isOwnedShape :: AstDoc -> AstIdent -> Bool
isOwnedShape doc ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing ordinal ->
    unit == astUnit doc && modul == astModule doc && not (null name)
      && validTopOrdinal ordinal
  _ -> False

-- | The cross-lane pre-check: a direct tail callee that is an owned
-- global but carries no single-method declaration is placed on
-- another lane (or outside the single-method inventory entirely) and
-- the REF lane cannot dispatch it. Pre-decline as a scope decline
-- with the callee named instead of reaching the helper's
-- uncovered-declaration refusal.
calleeEscape :: RefContext -> AstDoc -> AstItem -> Maybe String
calleeEscape ctx doc (AstBindGroup False [AstBind _ AstClosure{ closureBody = AstApp callee _ }])
  | Just key <- toStatic callee
  , isOwnedShape doc callee
  , key `notElem` map ridIdentity (rcDecls ctx)
  = Just ("ref tail callee escapes the single-method placement inventory: "
      ++ LM.prettyIdentity key)
calleeEscape _ _ _ = Nothing

-- | Attempt one placed entry through the REF lane: engage it, derive
-- the context from the validated request tables plus every
-- single-method placement declaration, pre-check the cross-lane
-- callee escape, and lower. 'Nothing' keeps the caller's own
-- verdict; 'Just' carries the lane verdict (scope declines stay
-- scope declines, derivation contradictions refuse as invalid
-- documents at the envelope).
refTailAttempt
  :: AstDoc
  -> [LM.Import]
  -> [LM.StaticEntry]
  -> [(LM.Identity, Integer, [MethodInfo])]
  -> (LM.Identity, Integer, [MethodInfo])
  -> String
  -> String
  -> Maybe (Either RefJoinRefusal [FinishedMethod])
refTailAttempt doc imports statics entries (ident, labelNum, infos) docHash srcHash = do
  (item, _) <- refEngage doc ident labelNum infos
  let decls = [decl | entry <- entries, Just decl <- [entryDecl entry]]
      ctx = refBuildContext imports statics decls
  -- Agreement and lowering run INSIDE the returned Either: engagement
  -- stays a Maybe (the caller keeps its own verdict when the lane does
  -- not engage), but an integrity contradiction must never degrade to
  -- Nothing and silently fall back.
  pure $ do
    agreeStaticKinds doc imports statics
    attemptLowered ctx docHash srcHash doc item
  where
    entryDecl (i,l,infs) = case refDeclFor i l infs of
      Just decl -> Just decl
      Nothing | first:_ <- infs, Right expected <- caseMethodInfos doc i, infs == expected
        -> refDeclFor i l [first]
      _ -> Nothing

-- | Lower one engaged item: the cross-lane callee escape pre-declines
-- before the helper runs; every other helper refusal classifies
-- through 'classifyRefJoin'. The classification needs no message
-- matching beyond that taxonomy because the probe already holds the
-- caller-side shape: all remaining helper failures name callee,
-- operand, context or agreement facts.
attemptLowered :: RefContext -> String -> String -> AstDoc -> AstItem -> Either RefJoinRefusal [FinishedMethod]
attemptLowered ctx docHash srcHash doc item =
  case calleeEscape ctx doc item of
    Just msg -> Left (RefScopeDecline msg)
    Nothing -> case lowerSelected ctx docHash srcHash doc item of
      Left msg -> Left (classifyRefJoin msg)
      Right method -> Right [method]

-- | Generic value application is a distinct semantic route. The exact
-- saturated REF helper remains unchanged and retains every arity gate.
lowerSelected :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerSelected ctx docHash srcHash doc item = case item of
  AstBindGroup False [AstBind _ AstClosure{ closureBody = AstApp callee args }]
    | applyValueCallee doc callee (length args) ->
        lowerApplyTailMethod ctx docHash srcHash doc item
  _ -> lowerRefTailMethod ctx docHash srcHash doc item

-- | Re-derive one REF method for assembly: route the placed entry
-- through the attempt with the assembly-built context and demand
-- exactly one method. The body alternative row is cross-checked
-- first (kind, arity and label against the probe and the placement:
-- a producer/envelope disagreement contradicts the assembly), then
-- engagement, agreement and lowering run as at lowering time. Every
-- failure classifies as a join contradiction: a supplied method that
-- cannot be re-derived contradicts the assembly, whatever the
-- lowering verdict once said. Scope declines never escape as
-- 'Nothing' here.
refAdaptEntry
  :: AstDoc
  -> ModuleRequest
  -> [(LM.Identity, Integer, [MethodInfo])]
  -> (LM.Identity, Integer, [MethodInfo])
  -> Either RefJoinRefusal FinishedMethod
refAdaptEntry doc req entries target@(ident, label, _) = do
  alt <- case [a | a <- mrBodyAlts req, rbaIdent a == ident] of
    [a] -> Right a
    _ -> Left (RefJoinContradiction
      ("assembly REF entry without exactly one body alternative: "
        ++ LM.prettyIdentity ident))
  shape <- case refForwardShape doc ident of
    Just (item, _) -> Right (RefBodyShape item Function 3)
    Nothing -> case refBodyShape doc ident of
      Just s -> Right s
      Nothing -> Left (RefJoinContradiction
        ("assembly REF alternative disagrees with the AST probe: "
          ++ LM.prettyIdentity ident))
  unless (rbaKind alt == rbsKind shape
      && rbaArity alt == rbsArity shape
      && rbaLabel alt == label)
    (Left (RefJoinContradiction
      ("assembly REF alternative disagrees with the placed entry: "
        ++ LM.prettyIdentity ident)))
  let attempt = case refForwardShape doc ident of
        Just _ -> refForwardTailAttempt
        Nothing -> refTailAttempt
  case attempt doc (mrImports req) (mrStatics req) entries target
       (mrDocHash req) (mrSrcHash req) of
    Nothing -> Left (RefJoinContradiction
      ("assembly REF entry does not engage: " ++ LM.prettyIdentity ident))
    Just (Left decline) -> Left (RefJoinContradiction
      ("assembly REF re-derivation refuses: " ++ show decline))
    Just (Right [method]) -> Right method
    Just (Right _) -> Left (RefJoinContradiction
      ("assembly REF re-derivation is not exactly one method: "
        ++ LM.prettyIdentity ident))

-- | Derivation-owned contradiction markers: context, declaration and
-- agreement refusals the join derivation itself can produce (a
-- malformed derived context, a declaration the document
-- contradicts, a stale placement, a re-derivation mismatch).
-- Everything else names a shape outside the lane and stays a scope
-- decline. The exact worker messages each class covers are pinned in
-- the join check; a helper message added later defaults to a scope
-- decline unless its wording shows a derivation contradiction, in
-- which case both this list and the check grow together.
contradictionMarkers :: [String]
contradictionMarkers =
  [ "ref tail caller declaration disagrees"
  , "ref tail callee declaration disagrees"
  , "ref tail caller kind disagrees"
  , "ref tail callee kind is not"
  , "ref tail caller has no declared info"
  , "ref tail callee has no declared info"
  , "ref tail placement"
  , "ref tail tables"
  , "ref tail static kinds"
  , "ref tail info index"
  , "ref tail owner is not"
  , "ref tail identity is not a top-level value"
  , "ref tail supplied method disagrees"
  , "ref tail declared"
  , "ref tail context"
  , "ref tail re-derived"
  -- Rich import-table contradictions (integrity class at the
  -- coordinator, never scope declines): decl/info rows outside the
  -- imports table, infos without decls or disagreeing with the
  -- imports-table order position, and duplicate decl/info rows.
  -- Scope-class import messages ('import arg rep is unknown',
  -- non-address statics at address positions, imported values as
  -- operands) deliberately stay out: they name unsupported shapes.
  , "ref tables name an import decl outside the imports table"
  , "ref tables name an import info outside the imports table"
  , "ref tables name an import info without a declared import"
  , "ref tail import info disagrees with imports position"
  , "ref tail import decl declares an identity more than once"
  , "ref tail import info declares an identity more than once"
  , "ref tail imported callee has no declared import"
  , "ref tail imported callee has no info index"
  , "ref tail import decl arity disagrees with arg reps"
  , "ref forward caller has no declared info"
  , "ref forward callee has no declared info"
  , "ref forward caller identity disagrees"
  , "ref forward caller declaration disagrees"
  , "ref forward callee declaration disagrees"
  , "ref forward caller kind is not"
  , "ref forward callee kind is not"
  , "ref forward tables"
  , "ref forward context"
  , "ref forward placement"
  , "ref forward owner is not"
  , "ref forward supplied method disagrees"
  , "ref forward re-derived"
  ]

-- | Classify one helper refusal: derivation contradictions refuse as
-- invalid documents, every other refusal names an unsupported shape.
classifyRefJoin :: String -> RefJoinRefusal
classifyRefJoin msg
  | any (`isPrefixOf` msg) contradictionMarkers = RefJoinContradiction msg
  | otherwise = RefScopeDecline msg

-- | Placement and declaration markers for the STM Main lane: a
-- lowering refusal carrying one of these fragments contradicts the
-- coordinator-derived request (missing or disagreeing placement
-- declaration, import row or resume row), so it refuses as a join
-- contradiction. Every other Main refusal names a source-shape
-- deviation (including the owed-work messages), so it stays a scope
-- decline. The fragments are closed: no source-shape deviation
-- message carries them (source arity disagreements say "disagrees
-- with its spine", never "with its declaration" or "with source
-- arity"; source "stm-main continuation ..." messages always say
-- "run continuation").
mainContradictionMarkers :: [String]
mainContradictionMarkers =
  [ "has no declared info"
  , "declares an identity more than once"
  , "disagrees with its declaration"
  , "declaration disagrees with source arity"
  , "has no placed resume decl"
  , "declares a resume identity more than once"
  , "kind is not a resume"
  , "arity disagrees with the single incoming result"
  , "index disagrees with the entry block allocation"
  , "imported target has no declared import"
  , "import decl declares an identity more than once"
  , "imported target has no info index"
  , "import info declares an identity more than once"
  , "import info index is negative"
  ]

-- | Classify one STM Main lowering refusal: placement and
-- declaration disagreements refuse as join contradictions, every
-- other refusal (unprovable source shapes, owed work) stays a scope
-- decline.
classifyMainJoin :: String -> RefJoinRefusal
classifyMainJoin msg
  | any (`isInfixOf` msg) mainContradictionMarkers = RefJoinContradiction msg
  | otherwise = RefScopeDecline msg

-- | Classify one forwarding-family message: recognition names a shape
-- outside every lowering lane (the VOID-only REF lane cannot bank two
-- physical refs, Apply keeps exact-arity functions on the direct path,
-- no explicit-stack forwarding exists), so the positive
-- ('refForwardDeclined') and every deviation refuse as scope declines.
-- Nothing here contradicts the bound request, and no 'ref forward'
-- message matches a 'classifyRefJoin' contradiction marker.
classifyRefForward :: String -> RefJoinRefusal
classifyRefForward msg = RefScopeDecline msg

-- | Attempt one item through the forwarding-family probe: 'Right'
-- carries the recognized physical facts, 'Left' the scope decline
-- naming the first source deviation.
refForwardAttempt :: AstDoc -> AstItem -> Either RefJoinRefusal RefForwardFacts
refForwardAttempt doc item = case refForwardDiagnosis doc item of
  Right facts -> Right facts
  Left msg -> Left (classifyRefForward msg)

-- | Lower one recognized forwarding item to its runnable method.
-- Recognition deviations stay scope declines; derivation
-- contradictions (bad context, placement disagreement) refuse as join
-- contradictions via 'classifyRefJoin', whose 'ref forward' markers
-- default to scope declines unless the message shows derivation
-- failure.
refForwardLower :: RefContext -> String -> String -> AstDoc -> AstItem -> Either RefJoinRefusal [FinishedMethod]
refForwardLower ctx docHash srcHash doc item =
  case lowerRefForwardMethod ctx docHash srcHash doc item of
    Right method -> Right [method]
    Left msg -> Left (classifyRefJoin msg)

-- | Attempt one placed entry through the forwarding lane: engage it
-- via the forwarding probe, derive the context from the validated
-- request tables plus every single-method placement declaration,
-- and lower. 'Nothing' keeps the caller's own verdict; 'Just'
-- carries the lane verdict. Mirrors 'refTailAttempt' so producer
-- and envelope agree by construction.
refForwardTailAttempt
  :: AstDoc
  -> [LM.Import]
  -> [LM.StaticEntry]
  -> [(LM.Identity, Integer, [MethodInfo])]
  -> (LM.Identity, Integer, [MethodInfo])
  -> String
  -> String
  -> Maybe (Either RefJoinRefusal [FinishedMethod])
refForwardTailAttempt doc imports statics entries (ident, _, _) docHash srcHash =
  case refForwardShape doc ident of
    Nothing -> Nothing
    Just (item, _) -> pure $ do
      agreeStaticKinds doc imports statics
      case lowerRefForwardMethod ctx docHash srcHash doc item of
        Right method -> Right [method]
        Left msg -> Left (classifyRefJoin msg)
  where
    decls = [decl | entry <- entries, Just decl <- [entryDecl entry]]
    ctx = refBuildContext imports statics decls
    entryDecl (i,l,infs) = refDeclFor i l
      [info | info <- infs, miName info == "b" ++ show l, miIndex info == fromInteger l, miKind info == Function]

-- | Resolve the extra placement declarations one Main lowering
-- verifies beyond its own entry declaration: a wrapper's callee is
-- import-resolved (no extra declaration); a forward needs its
-- continuation entry declaration; a continuation needs its worker
-- entry declaration, its owned-tail result-target declaration (an
-- imported tail resolves through the imports table instead), and its
-- two coordinator-placed resume declarations at entry-index +1/+2.
-- A driver needs one entry declaration per worker level, its direct
-- owned-tail result-target declaration (an imported tail resolves
-- through the imports table instead), one coordinator-placed resume
-- declaration per level at entry-index +level, and three
-- coordinator-placed print-finale declarations per print level; a
-- unit main1 needs its proven driver entry declaration, its direct
-- owned-tail result-target declaration (imported and rebuild tails
-- resolve through the imports and constructor tables instead), and
-- its single resume declaration at entry-index +1.
-- Every placed row is resolved through 'refDeclFor' over the placed
-- entry triples, so a missing or disagreeing row refuses here with
-- its precise message instead of reaching the lowering undeclared.
mainExtraDecls :: AstDoc -> [(LM.Identity, Integer, [MethodInfo])] -> LM.Identity -> Int -> Either RefJoinRefusal [RefInfoDecl]
mainExtraDecls doc entries ident entryIdx = do
  kind <- case classifyMainBinding doc ident of
    Right found -> Right found
    Left why -> Left (RefJoinContradiction
      ("STM Main entry classification disagrees with source: " ++ why))
  case kind of
    KindWRunImport _ -> Right []
    KindRunForward contKey -> (: []) <$> placedDecl "forward continuation" contKey
    KindRunContinuation _ -> do
      proof <- case mainRunContProof doc ident of
        Right found -> Right found
        Left why -> Left (RefJoinContradiction
          ("STM Main continuation proof disagrees with source: " ++ why))
      workerDecl <- placedDecl "continuation worker" (mrcWorker proof)
      targetDecls <- case mrcTail proof of
        ContTailOwned target _ -> (: []) <$> placedDecl "continuation result target" target
        ContTailImport _ _ -> Right []
        ContTailRebox _ -> Right []
      unless (toInteger entryIdx + 2 <= 2147483647)
        (Left (RefJoinContradiction
          ("STM Main continuation resume placement exceeds Info-index bounds: "
            ++ LM.prettyIdentity ident)))
      let outerDecl = RefInfoDecl (mainResumeOuterKey ident) ReturnPoint 1 (entryIdx + 1) ("b" ++ show (entryIdx + 1))
          innerDecl = RefInfoDecl (mainResumeInnerKey ident) ReturnPoint 1 (entryIdx + 2) ("b" ++ show (entryIdx + 2))
      Right (workerDecl : targetDecls ++ [outerDecl, innerDecl])
    KindWMainDriver -> do
      proof <- case mainWMainProof doc ident of
        Right found -> Right found
        Left why -> Left (RefJoinContradiction
          ("STM Main driver proof disagrees with source: " ++ why))
      let levels = mwmLevels proof
          count = length levels
      unless (toInteger entryIdx + toInteger count + 1 <= 2147483647)
        (Left (RefJoinContradiction
          ("STM Main driver resume placement exceeds Info-index bounds: "
            ++ LM.prettyIdentity ident)))
      workerDecls <- mapM (placedDecl "driver worker" . fst) levels
      targetDecls <- case mwmTail proof of
        WMainDirect (ContTailOwned target _) ->
          (: []) <$> placedDecl "driver result target" target
        WMainDirect _ -> Right []
        WMainPrint _ -> Right []
      printDecls <- case mwmTail proof of
        WMainDirect _ -> Right []
        WMainPrint _ ->
          let printRow i which rowKind arity off =
                RefInfoDecl (if which == "hput"
                               then mainPrintResumeKey ident i which
                               else mainPrintThunkKey ident i which)
                  rowKind arity (entryIdx + count + 3 * (i - 1) + off)
                  ("b" ++ show (entryIdx + count + 3 * (i - 1) + off))
          -- List order mirrors the lowering emission order (per
          -- level: the hput resume, then the outer and inner thunk
          -- bodies); the off values remain the placement index
          -- contract (+1 outer, +2 inner, +3 hput), so every index
          -- below is unchanged.
          in Right [ printRow i which rowKind arity off
                   | i <- [1 .. count]
                   , (which, rowKind, arity, off) <-
                       [("hput", ReturnPoint, 1, 3), ("outer", Thunk, 0, 1), ("inner", Thunk, 0, 2)] ]
      let resumeDecl level = RefInfoDecl (mainDriverResumeKey ident level)
            ReturnPoint 1 (entryIdx + level) ("b" ++ show (entryIdx + level))
      Right (workerDecls ++ targetDecls ++ map resumeDecl [1 .. count] ++ printDecls)
    KindMain1Unit -> do
      proof <- case mainMain1Proof doc ident of
        Right found -> Right found
        Left why -> Left (RefJoinContradiction
          ("STM Main unit proof disagrees with source: " ++ why))
      driverDecl <- placedDecl "main1 driver" (mm1Driver proof)
      targetDecls <- case mm1Tail proof of
        Main1TailOwned target _ ->
          (: []) <$> placedDecl "main1 result target" target
        Main1TailImport _ _ -> Right []
        Main1TailUnit _ -> Right []
      unless (toInteger entryIdx + 1 <= 2147483647)
        (Left (RefJoinContradiction
          ("STM Main unit resume placement exceeds Info-index bounds: "
            ++ LM.prettyIdentity ident)))
      let resumeDecl = RefInfoDecl (mainMain1ResumeKey ident)
            ReturnPoint 1 (entryIdx + 1) ("b" ++ show (entryIdx + 1))
      Right ([driverDecl] ++ targetDecls ++ [resumeDecl])
    _ -> Left (RefJoinContradiction
      ("STM Main attempt engages a non-lowered Main family: " ++ LM.prettyIdentity ident))
  where
    placedDecl role key = case
      [decl | (i, l, infs) <- entries, i == key, Just decl <- [refDeclFor i l infs]] of
      [decl] -> Right decl
      _ -> Left (RefJoinContradiction
        ("STM Main " ++ role ++ " placement disagrees with source block allocation: "
          ++ LM.prettyIdentity key))

-- | Derive the authoritative lowering context for one Main entry
-- plus its bound document item: the entry declaration resolved
-- through 'refDeclFor' over the placed entry triples, the extra
-- declarations from 'mainExtraDecls', and the validated request
-- tables. Shared by the lowering attempt and the collection join
-- gate so both derive the identical context.
mainJoinContext :: AstDoc -> [LM.Import] -> [LM.StaticEntry] -> [(LM.Identity, Integer, [MethodInfo])] -> LM.Identity -> Either RefJoinRefusal (RefContext, AstItem)
mainJoinContext doc imports statics entries ident = do
  (labelNum, infos) <- case [(l, infs) | (i, l, infs) <- entries, i == ident] of
    [(l, infs)] -> Right (l, infs)
    matches -> Left (RefJoinContradiction
      ("STM Main entry placement disagrees with source block allocation (placed entry triples: "
        ++ show (length matches) ++ "): "
        ++ LM.prettyIdentity ident))
  agreeStaticKinds doc imports statics
  item <- case mainBindingItem doc ident of
    Just found -> Right found
    Nothing -> Left (RefJoinContradiction
      ("STM Main entry placement disagrees with source block allocation (bound document item missing): "
        ++ LM.prettyIdentity ident))
  entryDecl <- case refDeclFor ident labelNum infos of
    Just decl -> Right decl
    Nothing -> Left (RefJoinContradiction
      ("STM Main entry placement disagrees with source block allocation (placed infos for entry label "
        ++ show labelNum ++ ": " ++ show (length infos) ++ "): "
        ++ LM.prettyIdentity ident))
  extraDecls <- mainExtraDecls doc entries ident (ridInfoIndex entryDecl)
  Right (refBuildContext imports statics (entryDecl : extraDecls), item)

-- | Attempt one placed entry through the STM Main lane: engage it,
-- derive the context from the validated request tables plus the
-- entry declaration and the lowering-verified extra declarations,
-- prove the request constructor table against the source document's
-- boxed rows ('ModuleStmMainTables.mkMainTables'), and lower through
-- the tables-carrying dispatch. Engagement is the five lowered
-- shapes only ('mainWRunImportShape', 'mainRunForwardShape',
-- 'mainRunContinuationShape', 'mainWMainShape', 'mainMain1Shape');
-- anything else keeps the caller's own verdict with 'Nothing'.
-- 'Just' carries the lane verdict. A tables-agreement failure
-- contradicts the bound request itself and refuses as a join
-- contradiction; lowering refusals classify through
-- 'classifyMainJoin' (unprovable-source refusals stay scope
-- declines, placement and declaration disagreements refuse as join
-- contradictions).
mainAttempt
  :: AstDoc
  -> [LM.Import]
  -> [LM.StaticEntry]
  -> [LM.Constructor]
  -> [(LM.Identity, Integer, [MethodInfo])]
  -> (LM.Identity, Integer, [MethodInfo])
  -> String
  -> String
  -> Maybe (Either RefJoinRefusal [FinishedMethod])
mainAttempt doc imports statics ctors entries (ident, _, _) docHash srcHash
  | not (mainWRunImportShape doc ident || mainRunForwardShape doc ident
      || mainRunContinuationShape doc ident || mainWMainShape doc ident
      || mainMain1Shape doc ident) = Nothing
  | otherwise = Just $ do
      (ctx, item) <- mainJoinContext doc imports statics entries ident
      mctx <- case mkMainTables doc ctors of
        Right tables -> Right tables
        Left why -> Left (RefJoinContradiction
          ("STM Main constructor tables disagree with source: " ++ why))
      case lowerMainBindingMethodWith ctx mctx docHash srcHash doc item of
        Right methods -> Right methods
        Left why -> Left (classifyMainJoin why)
