-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded source-derived REF/boxed-Int cases and constructor-only lets.
-- Every suspension owns an explicit
-- return point; Java locals are reconstructed from incoming banks and saved
-- stack payloads. External callable shapes are never guessed: Apply consumes
-- source-proven lifted values and the source case proves its result lanes.
module ModuleRefCaseLower
  ( unboxedCaseConstructor, caseShape, supportedCaseShape, caseMethodInfos, casePrivateInfos, caseResumeLayout, caseGlobalRefs, entryKind, lowerRefCaseMethods, schedPrivateCount, caseSpineScopes, requestSpineScopes, sourceLabel, refBodyOf ) where

import ModuleGlobalRefs (caseGlobalRefs)
import ModuleParkedInputLower (parkedInputShape, parkedBlockLayout, parkedPrivateCount)
import ModuleLocalFunctionInfo (deriveLexicalInfosWithMembers, lexicalRouteIsStandalone)
import ModulePrivateInfo (closedLetSource, closedLetMethods)
import Control.Monad (foldM, unless)
import Data.List (sortOn)
import Data.Maybe (isJust)
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral, applyValueCallee)
import ModuleRefTailLower (voidPrimIdentity, externalFunctionValue)
import ModuleRequest
import ModuleBoxedFpCaseLower (boxedFpCaseShape, lowerBoxedFpCaseMethods)
import ModuleBoxedDoubleCaseLower (boxedDoubleCaseShape, lowerBoxedDoubleCaseMethods)
import ModuleIntConstructorLetLower
import ModuleFpFmaCallLower
import ModuleDoubleFmaCallLower
import ModuleFpFmaLower (fpFmaShape, lowerFpFmaMethod)
import ModuleClosedLiteralCafPlan
  (closedLiteralCafEntryInfo, closedLiteralCafPlan, closedLiteralCafShape, lowerClosedLiteralCafMethods)
import ModuleSchedSeq
  (SchedScrut (..), SchedSite (..), SchedTail (..), SchedSat (..)
  , schedSeqShape, schedSeqLayout
  , schedCase, schedScrut, schedSaved, schedIncomingR
  , schedSiteFrees, schedTailFrees
  , unitTupleCon, walkSites)
import ModuleRuntimeMVar (mvarAllocOps, mvarEnterOps, mvarProjectOps, mvarPutOps, mvarTakeOps, forkOps)
import ModuleSchedSat (SatCapture (..), SatCaptureSite (..), satCaptureOps, satCapturePlan, satPrivateInfo)
import ModuleSchedCatch
  ( CatchPush (..), CatchTrampoline (..)
  , catchEnterOps, catchPopOps, catchPushOps, catchTrampolineOps, catchTrampolinePrefix
  , checkCatchEnter, checkCatchPop, checkCatchPush, checkCatchTrampoline )
import ModuleStmMainLower (mainMain1Shape, mainRunContinuationShape, mainWMainProof, mainWMainShape, mwmLevels)

-- | Order-preserving duplicate removal with 'Data.Set': the exact
-- output of 'Data.List.nub' (first occurrences in order) in
-- @O(n log n)@ instead of @O(n^2)@.
ordNub :: Ord a => [a] -> [a]
ordNub = ordNubOn id

-- | Keyed order-preserving duplicate removal, exact 'nub' output for
-- a key that is injective on the element equality.
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | 'AstIdent' carries no 'Ord' instance; dedup on its exact identity
-- key (every field 'Eq' compares), so 'ordNubIdent' agrees with 'nub'
-- on every input.
ordNubIdent :: [AstIdent] -> [AstIdent]
ordNubIdent = ordNubOn identKey
  where
    identKey i =
      ( entityCode (identEntity i), identUnit i, identModule i
      , identNamespace i, identName i, identParent i, identOrdinal i
      )
    entityCode BindingEntity = 0 :: Int
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- Note [INV-QUAL-004 Strict totality]
-- 'strictMax', 'lastSlotDefault', 'indexMaybe' and 'lastPairFirst'
-- are the total replacements for the partial 'maximum', 'last' and
-- ('!!') below: identical on non-empty/in-range inputs, fail-closed
-- (the seed default, or 'Nothing') outside instead of crashing.
strictMax :: Int -> [Int] -> Int
strictMax !m [] = m
strictMax !m (x : xs)
  | x > m = strictMax x xs
  | otherwise = strictMax m xs

lastSlotDefault :: [Int] -> Int
lastSlotDefault xs = go 2 xs
  where
    go !acc [] = acc
    go _ (y : ys) = go y ys

indexMaybe :: [a] -> Int -> Maybe a
indexMaybe xs n = go n xs
  where
    go !_ [] = Nothing
    go !k (y : ys)
      | k == 0 = Just y
      | k > 0 = go (k - 1) ys
      | otherwise = Nothing

lastPairFirst :: [(Int, b)] -> Maybe Int
lastPairFirst [] = Nothing
lastPairFirst [(n, _)] = Just n
lastPairFirst (_ : xs) = lastPairFirst xs

key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
key _ = Nothing

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. The per-method lowering scopes below build one 'RefCaseIndex'
-- (single linear pass per table) and route every per-operand table
-- probe through it: statics slots, binding membership, externals
-- rows and source bindings resolve at @O(log N)@ instead of per-node
-- list rebuilds plus linear scans. Counts ride alongside so
-- uniqueness refusals stay exact.

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | Exact identity key for one source identity
-- (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Prebuilt per-lowering table indexes, built once per entry in one
-- linear pass per table (See Note [B3 Plan Fp Mod Perf]).
data RefCaseIndex = RefCaseIndex
  { rciStatics :: Map.Map String (Int, String, Int)
  , rciBindings :: Set.Set String
  , rciExtRows :: Map.Map AstIdentKey [(Integer, String, Maybe [AstRep], Maybe Bool)]
  , rciSource :: Map.Map String (Int, (AstBinder, AstRhs))
  } deriving (Eq, Show)

-- | Build every per-lowering index in one linear pass per table.
-- Multiplicities ride alongside so singleton lookups below refuse
-- exactly as the old list scans did
-- (See Note [B3 Plan Fp Mod Perf]).
refCaseIndexOf :: AstDoc -> ModuleRequest -> RefCaseIndex
refCaseIndexOf doc req = RefCaseIndex statics bindings exts srcs
  where
    statics = Map.fromListWith combineStatic
      [(LM.identityKey (LM.staticEntryId row), (i, LM.staticEntryKind row, 1 :: Int)) | (i, row) <- zip [0 :: Int ..] (mrStatics req)]
    bindings = Set.fromList (map (LM.identityKey . mbId) (mrBindings req))
    exts = Map.fromListWith (++) [(astIdentKey i, [(arity, lf, reps, dead)]) | AstExternal i arity lf _ reps dead <- astExternals doc]
    srcs = Map.fromListWith combineSource
      [(LM.identityKey k, (1 :: Int, (b, r))) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds, Just k <- [key (binderIdent b)]]
    combineStatic (_, _, cNew) (x, y, cOld) = (x, y, cNew + cOld)
    combineSource _ (cOld, x) = (cOld + 1, x)

-- | Exact source binding: 'Just' only for a unique match, mirroring
-- 'source' (See Note [B3 Plan Fp Mod Perf]).
rciSourceOf :: RefCaseIndex -> LM.Identity -> Maybe (AstBinder, AstRhs)
rciSourceOf rcx ident = case Map.lookup (LM.identityKey ident) (rciSource rcx) of
  Just (1, br) -> Just br
  _ -> Nothing

source :: AstDoc -> LM.Identity -> Maybe (AstBinder, AstRhs)
-- The unique binding for one top-level identity, whatever group
-- size GHC chose: worker/worker splits and recursive groups bind
-- several binders in one group, and each member's shape is judged on
-- its own right-hand side, so group size never decides the lookup.
-- Uniqueness is still enforced: a duplicated identity refuses.
source doc ident = case [(b,r) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds,
                                    key (binderIdent b) == Just ident] of
  [(b,r)] -> Just (b,r)
  _ -> Nothing

caseShape :: AstDoc -> LM.Identity -> Bool
caseShape doc ident | fpFmaCallShape doc ident || doubleFmaCallShape doc ident = True
caseShape doc ident | fpFmaShape doc ident = True
caseShape doc ident | boxedDoubleCaseShape doc ident = True
caseShape doc ident | boxedFpCaseShape doc ident = True
caseShape doc ident = oldResult || schedSeqShape doc ident
  where
    -- A dead-end marker never decides the probe: a bottoming case
    -- worker GHC proved never to return (a case ending in an
    -- 'error' call) still evaluates its scrutinee and dispatches on
    -- it when entered, so the dead-end flag is an optimization
    -- license, never a lane restriction. The structural gates below
    -- (formal shapes, callee proofs, constructor plans, the Int
    -- CAF gate) admit or refuse the body on its own shape.
    -- Workers take any number of void-or-lifted formals: the entry
    -- sequence spills every lifted formal to its own slot and the
    -- banks and MethodInfo count them generically, so the historical
    -- two-formal/one-lifted bound was probe narrowness, not a
    -- lowering limit (the 62-local slot bound still applies
    -- downstream). Only the integral word family admits alongside
    -- void and lifted: floats, doubles and addresses stay out, and
    -- the body is analyzed after join inlining (a no-op without
    -- joins, so legacy admissions never change).
    oldResult = case source doc ident of
      Just (_,rhs@AstClosure{closureUpdate = "reentrant", closureFree = [],
        closureArgs = args@(_:_), closureTypeReps = Just reps})
        | resultRepOk reps && all formalRepOk args
        , AstCase{} <- bestEffortBody rhs -> True
      Just (_,AstClosure "reentrant" _ [] args@(_:_) (AstApp fun actuals) (Just [AstRep "lifted"]) _)
        | length args <= 2, all ((== [AstRep "int"]) . binderReps) args
        , [()] == [() | AstExternal target _ _ _ _ _ <- astExternals doc,target==fun]
        , externalFunctionValue doc fun || (not (null actuals) && applyValueCallee doc fun (length actuals))
        , all (\arg -> case arg of AstVar v -> key v /= Nothing || v == voidPrimIdentity; AstLitArg _ -> False) actuals -> True
      Just _ | closedLiteralCafShape doc ident -> True
      Just (_,AstClosure _ _ _ _ AstLet{} _ _) -> either (const False) (const True) (constructorPlan doc ident)
      Just (_,AstClosure "updatable" "caf" [] [] body@AstCase{} (Just [AstRep "lifted"]) _) -> intCase body
      -- Established families keep priority; the sequencing spine is
      -- OR-ed at the function level above so a guarded boolean False
      -- (e.g. 3-formal scheduler case) still falls through.
      _ -> False
    intCase (AstCase _ _ (AlgAlt tc) _) = canonical TyconEntity "Int" tc
    intCase _ = False

-- A broad syntactic case probe is not a claim that its entire body is
-- supported. New lexical lowering may engage only after this exact old-family
-- source/liveness check fails; accepted established cases retain priority.
supportedCaseShape :: AstDoc -> LM.Identity -> Bool
supportedCaseShape doc ident=either (const False) (const True) (caseResumeLayout doc ident)

constructorPlan :: AstDoc -> LM.Identity -> Either String IntConstructorLet
constructorPlan doc ident = do
  ctors <- mapM row (astConstructors doc)
  lowerIntConstructorLet doc ctors ident
  where
    row (AstConstructor con _ tag _ (FieldReps reps)) = do
      ci <- case con of
        AstIdent ConstructorEntity (Just u) (Just m) "d" n parent ordinal
          | not (null u), not (null m), not (null n)
          , maybe True (\o -> o >= 0 && o <= 2147483647) ordinal ->
            Right (LM.Identity "constructor" u m n "d" (fmap fromInteger ordinal) parent)
        _ -> Left "constructor-let source constructor lacks a full identity"
      unless (tag >= 0 && tag <= 2147483647) (Left "constructor-let source tag out of range")
      pure (LM.Constructor ci (fromInteger tag) (map repSpelling reps))
    row _ = Left "constructor-let source constructor table contains an unboxed layout"

entryKind :: AstRhs -> InfoKind
entryKind (AstClosure "updatable" _ _ _ _ _ _) = Thunk
entryKind _ = Function

bodyOf :: AstRhs -> AstExpr
bodyOf AstClosure{closureBody = e} = e
bodyOf _ = AstLit NullAddrLiteral
argsOf :: AstRhs -> [AstBinder]
argsOf AstClosure{closureArgs = bs} = bs
argsOf _ = []
repsOf :: AstRhs -> Maybe [AstRep]
repsOf AstClosure{closureTypeReps = rs} = rs
repsOf _ = Nothing

locals :: AstExpr -> [AstIdent]
locals e = case e of
  AstCase scrut b _ as -> locals scrut ++ [binderIdent b] ++ concat
    [map binderIdent bs ++ locals r | AstAlt _ bs r <- as]
  _ -> []

-- | Integral machine-word representations: the value rides a JVM long
-- (the @W@ bank and word JVM locals), never a reference. This covers
-- GHC's signed and unsigned integral unboxed families on the 64-bit
-- machine model. Floating-point (@float@/@double@), addresses and
-- lifted\/void reps are never words. See Note [Nested data dispatch
-- with multi-save resumes] in this module for the lane that consumes it.
isWordRep :: AstRep -> Bool
isWordRep (AstRep s) = s `elem`
  ["int","int8","int16","int32","int64","word","word8","word16","word32","word64"]

-- | Result representations the general case lane returns: void, one
-- lifted value, or one integral word. Anything else (including
-- multi-value results) refuses.
resultRepOk :: [AstRep] -> Bool
resultRepOk [] = True
resultRepOk [r] = r == AstRep "lifted" || isWordRep r
resultRepOk _ = False

-- | Formal representations the general case lane stages: void, one
-- lifted value, or one integral word per formal.
formalRepOk :: AstBinder -> Bool
formalRepOk b = case binderReps b of
  [] -> True
  [r] -> r == AstRep "lifted" || isWordRep r
  _ -> False

canonical :: Entity -> String -> AstIdent -> Bool
canonical entity name i = identEntity i == entity && identName i == name
  && identUnit i == Just "ghc-internal" && identModule i == Just "GHC.Internal.Types"
  && identNamespace i == (if entity == ConstructorEntity then "d" else "t")
  && identParent i == Nothing && identOrdinal i == Nothing

free :: AstExpr -> [AstIdent]
free e = ordNubIdent $ case e of
  AstApp f as -> [v | v <- f : [a | AstVar a <- as], key v == Nothing, v /= voidPrimIdentity]
  AstCon _ as _ -> [v | AstVar v <- as, key v == Nothing, v /= voidPrimIdentity]
  AstOp _ as _ _ -> [v | AstVar v <- as, key v == Nothing, v /= voidPrimIdentity]
  AstCase s b _ as -> free s ++ concat
    [filter (`notElem` (binderIdent b : map binderIdent bs)) (free r) | AstAlt _ bs r <- as]
  _ -> []

-- Note [Nested data dispatch with multi-save resumes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The general reentrant-worker case lane compiles arbitrarily nested
-- data dispatch over any algebraic type constructor (not just @List@
-- and @Int#@): single-data-alt unpacking without a tag check (GHC only
-- generates a single data alternative when the constructor is proven),
-- multi-data-alt tag dispatch through the established
-- @Con.info@\/@Info.tag@ window, @DEFAULT@-only effect cases, unboxed
-- tuple multi-results of any arity (including pair-returning workers),
-- primitive-typed cases (primop scrutinees evaluate inline with no
-- resume; application scrutinees suspend like algebraic ones), boxed
-- data-constructor terminals (allocated with the real constructor
-- @Info@ through @Con.make@ plus the established allocation charge),
-- and any integral machine-word formal/result representation.
--
-- Two structural facts make this sound. First, STG @let-no-escape@
-- groups are join points: they are entered, never shared as values,
-- so inlining them at every saturated call site is exact beta
-- reduction (no sharing change, no capture: GHC uniques are module
-- unique). Recursive join groups refuse loudly instead. Second, every
-- resume extracts what it needs from the register banks BEFORE popping
-- its saved values: bank restores republish @r[0]@\/@w[0]@, so a resume
-- that unpacks or dispatches after popping would observe its own saved
-- values instead of the delivered result. The prologue order (tag and
-- field extraction, then pops, then dispatch on a local) keeps the
-- delivered banks intact for any saved set, so any number of saved
-- references and words admits (the single-save cap was a validation
-- convenience, not a soundness bound). Saved counts still agree
-- exactly with the layout claims; anything else refuses.
-- See Note [Nested data dispatch with multi-save resumes] in
-- FinishedMethod (the generalized saved-pop windows).
-- Unboxed products are bank contracts, never boxed constructor-table rows:
-- the void/unit workers plus the parked awaitPark status snapshot triple.
-- Pairs (@(#,#)@\/@Tuple2#@) and wider tuples follow the same naming rule
-- as triples, so the predicate admits the whole tuple family by arity
-- instead of enumerating spellings. Anything outside the tuple layout or
-- without tag 1 still refuses.
-- Note [Join-inline budget]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'inlineRefJoins' used to substitute every join and only afterwards
-- check @countNodes out <= 8 * before + 64@: a cascading
-- @AstLetNoEscape@ diamond (two saturated calls per level, each join
-- body nesting the next level) doubles the tree per level, so depth
-- 24 materializes ~2^24 nodes (tens of gigabytes) BEFORE the guard
-- ever ran. Worse, 'bestEffortBody' ran that same unbounded expansion
-- inside the 'caseShape' probe for every reentrant binding of every
-- scanned module, which is how the envelope ate 60GB+ twice. The fix
-- checks the budget ONLINE, before performing each substitution: use
-- sites are counted and body sizes measured first (both strict single
-- passes), the exact post-substitution size is computed
-- arithmetically (beta reduction replaces one argument atom with
-- another, so the projection is exact, never an estimate), and the
-- substitution runs only when the exact projection fits
-- @8 * topSize + 64@. Refusals therefore cost O(input) counting work
-- with O(1) extra residency instead of O(2^N) materialization. Sizes
-- are threaded bottom-up (every 'go' result carries its exact node
-- count, so growth is decided arithmetically before it allocates),
-- and a final exact recount defends the arithmetic: any drift fails
-- closed, never miscompiles. Additionally, 'bestEffortBody' skips
-- bodies without joins (the common probe path stays a no-op) and
-- declines huge join bodies without expanding them, leaving the loud
-- refusal to 'refBodyOf'. Every count on the refusal path is capped:
-- 'countNodes' unfolds shared subtrees per occurrence, so an
-- unbounded count over a cascading diamond visits O(2^N) occurrences
-- before any bound below ever runs. 'countNodesUpTo' returns the
-- exact count below the input bound and reports past it in O(bound)
-- time, so the probe ('bestEffortBody') and the inliner
-- ('inlineRefJoins') cap first and probe for joins only on small
-- inputs.
-- | Hard input bound for join inlining: single bodies above this node
-- count refuse instead of risking a residency blowup in a predicate
-- probe. Real worker bodies are hundreds of nodes; the bound is
-- orders of magnitude above them and only bites on adversarial or
-- degenerate cascades.
joinInlineMaxInputNodes :: Int
joinInlineMaxInputNodes = 20000
-- | Output budget for one inlining: the exact historical post-check
-- (@8 * before + 64@), now enforced online before each substitution.
joinInlineBudget :: Int -> Int
joinInlineBudget topSize = 8 * topSize + 64
-- | Cheap single-pass probe: whether an expression contains any
-- @let-no-escape@ group at all (inside bodies and binders alike).
hasLetNoEscape :: AstExpr -> Bool
hasLetNoEscape e = case e of
  AstLetNoEscape _ _ _ -> True
  AstCase s _ _ as -> hasLetNoEscape s || any (hasLetNoEscape . altBody) as
  AstLet _ binds b -> any (hasRhs . bindRhs) binds || hasLetNoEscape b
  AstTick _ b -> hasLetNoEscape b
  _ -> False
  where
    altBody (AstAlt _ _ r) = r
    bindRhs (AstBind _ rhs) = rhs
    hasRhs rhs@AstClosure{} = hasLetNoEscape (closureBody rhs)
    hasRhs _ = False
-- | Count saturated uses of one join in a continuation, with the exact
-- shadowing rules of 'substJoin' (a subtree that rebinds the join
-- contributes no uses and is left alone downstream). Arity
-- disagreement refuses here, exactly as substitution would. The two
-- traversals must agree; the exact recount in 'inlineRefJoins' fails
-- closed on any drift.
countUses :: AstIdent -> Int -> AstExpr -> Either String Int
countUses f arity = go
  where
    go (AstApp g args)
      | g == f = do
          unless (length args == arity)
            (Left "REF join arity disagrees at use site")
          pure 1
      | otherwise = pure 0
    go (AstCon _ _ _) = pure 0
    go (AstOp _ _ _ _) = pure 0
    go (AstLit _) = pure 0
    go (AstCase scrut b _ alts)
      | binderIdent b == f || any shadowed alts = pure 0
      | otherwise = do
          n0 <- go scrut
          ns <- mapM goAlt alts
          pure (n0 + sum ns)
    go (AstLet _ binds bd)
      | any shadowBind binds = pure 0
      | otherwise = do
          n0 <- goBinds binds
          n1 <- go bd
          pure (n0 + n1)
    go (AstLetNoEscape _ binds bd)
      | any shadowBind binds = pure 0
      | otherwise = do
          n0 <- goBinds binds
          n1 <- go bd
          pure (n0 + n1)
    go (AstTick _ bd) = go bd
    goAlt (AstAlt _ _ r) = go r
    goBinds [] = pure 0
    goBinds (AstBind _ rhs : rest) = do
      n0 <- goRhs rhs
      n1 <- goBinds rest
      pure (n0 + n1)
    goRhs rhs@AstClosure{} = go (closureBody rhs)
    goRhs _ = pure 0
    shadowed (AstAlt _ bs _) = any ((== f) . binderIdent) bs
    shadowBind (AstBind b _) = binderIdent b == f
-- | Best-effort join body for predicates: inline @let-no-escape@
-- groups when possible, otherwise analyze the original body so legacy
-- admissions never change. Bodies without joins skip the inliner
-- entirely, and huge join bodies decline without expanding (see Note
-- [Join-inline budget]); the lowering path still refuses loudly via
-- 'refBodyOf'.
bestEffortBody :: AstRhs -> AstExpr
bestEffortBody rhs
  | occSize > joinInlineMaxInputNodes = body
  | not (hasLetNoEscape body) = body
  | otherwise = case inlineRefJoins body of
      Right inlined -> inlined
      Left _ -> body
  where
    body = bodyOf rhs
    -- Capped occurrence count (See Note [Join-inline budget]): an
    -- unbounded 'countNodes' would itself unfold a cascading join
    -- diamond per occurrence before the bound above ever ran.
    occSize = countNodesUpTo joinInlineMaxInputNodes body
-- | Join-inlined body for lowering: @let-no-escape@ groups must inline
-- (or refuse loudly) before case analysis, since every resume position
-- is a case, an application or a constructor.
refBodyOf :: AstDoc -> LM.Identity -> Either String AstExpr
refBodyOf doc ident = do
  (_, rhs) <- maybe (Left "REF case binding is absent from source") Right (source doc ident)
  inlineRefJoins (bodyOf rhs)
-- | Inline non-recursive @let-no-escape@ join groups (see Note [Nested
-- data dispatch with multi-save resumes]). Each saturated use
-- beta-reduces in place with freshly renamed binders, so duplicated
-- copies stay distinct for resume placement. Recursive groups refuse;
-- regular @let@s are left for downstream lanes or refusal.
inlineRefJoins :: AstExpr -> Either String AstExpr
inlineRefJoins top
  -- The occurrence count below is capped (see Note [Join-inline
  -- budget]): an unbounded 'countNodes' would itself unfold a
  -- cascading join diamond per occurrence before the input bound ever
  -- ran. The common probe path has no joins: keep the legacy no-op
  -- without paying for a single substitution pass.
  | topSize > joinInlineMaxInputNodes =
      Left "REF join inline budget exceeded: source body exceeds the inline input bound"
  | not (hasLetNoEscape top) = Right top
  | otherwise = do
      (out, _, outSize) <- go 0 top
      -- Exact arithmetic below tracks every size; the recount defends
      -- it and forces the result spine (See Note [Join-inline budget]).
      unless (outSize <= budget && countNodes out <= budget)
        (Left "REF join inline budget exceeded: nested joins duplicate faulting code")
      pure out
  where
    topSize = countNodesUpTo joinInlineMaxInputNodes top
    budget = joinInlineBudget topSize
    -- 'go' returns the rewritten subtree with its EXACT node count
    -- (same units as 'countNodes'), so every growth step is decided
    -- arithmetically before it allocates.
    go :: Integer -> AstExpr -> Either String (AstExpr, Integer, Int)
    go fresh e@(AstApp _ args) = pure (e, fresh, 1 + length args)
    go fresh e@(AstCon _ args _) = pure (e, fresh, 1 + length args)
    go fresh e@(AstOp _ args _ _) = pure (e, fresh, 1 + length args)
    go fresh e@(AstLit _) = pure (e, fresh, 1)
    go fresh (AstTick s body) = do
      (body', fresh', sz) <- go fresh body
      pure (AstTick s body', fresh', 1 + sz)
    go fresh (AstCase scrut b typ alts) = do
      (scrut', fresh1, ssz) <- go fresh scrut
      (alts', fresh2, asz) <- threadAlts fresh1 alts 0
      pure (AstCase scrut' b typ alts', fresh2, 1 + ssz + asz)
    go fresh (AstLet rec binds body) = do
      (binds', fresh1, bsz) <- threadBinds fresh binds 0
      (body', fresh2, bodysz) <- go fresh1 body
      pure (AstLet rec binds' body', fresh2, 1 + bsz + bodysz)
    go fresh (AstLetNoEscape rec binds body)
      | rec = Left "REF recursive join group needs out-of-line join methods"
      | otherwise = do
          mapM_ (checkJoinBind binds) binds
          (binds', fresh1, _) <- threadBinds fresh binds 0
          (body', fresh2, bodysz) <- go fresh1 body
          -- The group wrapper and the templates are dropped by
          -- inlining; every surviving copy is gated in 'inlineStep',
          -- so the continuation alone decides the budget (under
          -- 'countNodes' a subtree never exceeds its final tree).
          inlineAll (body', fresh2, bodysz) binds'
      where
        inlineAll acc [] = pure acc
        inlineAll (cont, fr, sz) (AstBind b rhs : rest) = do
          (cont', fr', sz') <- inlineStep (cont, fr, sz) (AstBind b rhs)
          seq cont' (seq fr' (seq sz' (inlineAll (cont', fr', sz') rest)))
    threadBinds n [] acc = pure ([], n, acc)
    threadBinds n (AstBind b rhs : rest) acc = do
      (rhs', n', sz) <- goRhs n rhs
      (rest', n'', acc') <- threadBinds n' rest (acc + sz)
      pure (AstBind b rhs' : rest', n'', acc')
    goRhs n rhs@AstClosure{closureBody = body} = do
      (body', n', sz) <- go n body
      pure (rhs { closureBody = body' }, n', sz)
    goRhs n rhs@(AstConRhs _ _ args _) = pure (rhs, n, 1 + length args)
    threadAlts n [] acc = pure ([], n, acc)
    threadAlts n (AstAlt c bs r : rest) acc = do
      (r', n', sz) <- go n r
      (rest', n'', acc') <- threadAlts n' rest (acc + sz)
      pure (AstAlt c bs r' : rest', n'', acc')
    checkJoinBind binds (AstBind b rhs) =
      let others = [binderIdent b' | AstBind b' _ <- binds, binderIdent b' /= binderIdent b]
          rhsBody = case rhs of AstClosure{closureBody = bdy} -> bdy; _ -> bodyOf rhs
      in do
        unless (not (mentions (binderIdent b) rhsBody))
          (Left "REF join group is recursive and needs out-of-line join methods")
        mapM_ (\o -> unless (not (mentions o rhsBody))
          (Left "REF join group shares members and needs out-of-line join methods")) others
    -- | Inline one join after proving the exact projection fits the
    -- budget. Each saturated use site (@1 + arity@ nodes) becomes one
    -- beta-reduced body copy (@bodySize@ nodes: beta replaces one
    -- argument atom with another, so sizes are exact), hence
    -- @projected = contSize + uses * (bodySize - 1 - arity)@.
    inlineStep (cont, fr, contSize) (AstBind b rhs) = case rhs of
      AstClosure{closureArgs = formals, closureBody = rhsBody} -> do
        let bodySize = countNodes rhsBody
            f = binderIdent b
        uses <- countUses f (length formals) cont
        let projected = contSize + uses * (bodySize - 1 - length formals)
        unless (projected <= budget)
          (Left "REF join inline budget exceeded: nested joins duplicate faulting code")
        let (freshBody, fr') = freshenBinders fr rhsBody
        (out, _) <- substJoin f formals freshBody cont
        unless (not (mentions f out))
          (Left "REF join use escapes saturated calls and needs out-of-line join methods")
        pure (out, fr', projected)
      _ -> Left "REF join binder lacks a function body"
-- | Rename every case and alternative binder in a copied join body to a
-- fresh negative ordinal (GHC source ordinals are non-negative), so
-- duplicated copies stay distinct for resume placement. Free variables
-- (join formals, globals) keep their identity for beta substitution.
freshenBinders :: Integer -> AstExpr -> (AstExpr, Integer)
freshenBinders fresh e = run fresh e []
  where
    run :: Integer -> AstExpr -> [(AstIdent, AstIdent)] -> (AstExpr, Integer)
    run n expr m = case expr of
      AstCase scrut b typ alts ->
        let (b', n1) = freshBinder n b
            (scrut', n2) = run n1 scrut m
            (alts', n3) = runAlts n2 alts ((binderIdent b, binderIdent b') : m)
        in (AstCase scrut' b' typ alts', n3)
      AstLet rec binds body ->
        let (binds', n1) = runBinds n binds m
            (body', n2) = run n1 body m
        in (AstLet rec binds' body', n2)
      AstLetNoEscape rec binds body ->
        let (binds', n1) = runBinds n binds m
            (body', n2) = run n1 body m
        in (AstLetNoEscape rec binds' body', n2)
      AstTick s body ->
        let (body', n') = run n body m
        in (AstTick s body', n')
      _ -> (renameUses m expr, n)
    runAlts n [] _ = ([], n)
    runAlts n (AstAlt c bs r : rest) m =
      let (bs', n1, m1) = freshBindersList n bs m
          (r', n2) = run n1 r m1
          (rest', n3) = runAlts n2 rest m
      in (AstAlt c bs' r' : rest', n3)
    -- Let binders keep their identity (they are eliminated by
    -- inlining or refused downstream); only case and alternative
    -- binders freshen, since only case placement keys on them.
    runBinds n [] _ = ([], n)
    runBinds n (AstBind b rhs : rest) m =
      let (rhs', n1) = runRhs n rhs m
          (rest', n2) = runBinds n1 rest m
      in (AstBind b rhs' : rest', n2)
    runRhs n rhs@AstClosure{} m =
      -- Join formals stay put for beta substitution; only the body
      -- binders freshen.
      let (body', n') = run n (closureBody rhs) m
      in (rhs { closureBody = body' }, n')
    runRhs n rhs _ = (rhs, n)
    freshBindersList n [] m = ([], n, m)
    freshBindersList n (b : bs) m =
      let (b', n1) = freshBinder n b
          m1 = (binderIdent b, binderIdent b') : m
          (bs', n2, m2) = freshBindersList n1 bs m1
      in (b' : bs', n2, m2)
    freshBinder n b =
      let n' = if n >= 0 then -1 else n - 1
      in (b { binderIdent = (binderIdent b) { identOrdinal = Just n' } }, n')
    renameUses m (AstApp f args) = AstApp (applyRen m f) (map (renameArg m) args)
    renameUses m (AstCon c args reps) = AstCon c (map (renameArg m) args) reps
    renameUses m (AstOp op args reps ty) = AstOp op (map (renameArg m) args) reps ty
    renameUses _ x = x
    renameArg m (AstVar v) = AstVar (applyRen m v)
    renameArg _ a = a
    applyRen m v = case lookup v m of Just v' -> v'; Nothing -> v
-- | Substitute one join at every saturated application, beta-reducing
-- formals to actuals. Returns the rewritten tree and the use count.
-- Non-saturated or escaping uses stay put and fail the post-check in
-- 'inlineRefJoins'.
substJoin :: AstIdent -> [AstBinder] -> AstExpr -> AstExpr -> Either String (AstExpr, Int)
substJoin f formals body cont = go cont
  where
    go (AstApp g args)
      | g == f = do
          unless (length args == length formals)
            (Left "REF join arity disagrees at use site")
          b <- beta formals args body
          pure (b, 1)
      | otherwise = pure (AstApp g args, 0)
    go e@(AstCon _ _ _) = pure (e, 0)
    go e@(AstOp _ _ _ _) = pure (e, 0)
    go e@(AstLit _) = pure (e, 0)
    -- GHC uniques guarantee no nested binder shadows the join, but a
    -- shadowed subtree is left alone so the escape post-check refuses
    -- loudly instead of miscompiling.
    go e@(AstCase scrut b typ alts)
      | binderIdent b == f || any (\(AstAlt _ bs _) -> any ((== f) . binderIdent) bs) alts =
          pure (e, 0)
      | otherwise = do
          (scrut', n0) <- go scrut
          (alts', ns) <- fmap unzip (mapM goAlt alts)
          pure (AstCase scrut' b typ alts', n0 + sum ns)
    go e@(AstLet rec binds bd)
      | any (\(AstBind b _) -> binderIdent b == f) binds = pure (e, 0)
      | otherwise = do
          (binds', n0) <- goBinds binds
          (body', n1) <- go bd
          pure (AstLet rec binds' body', n0 + n1)
    go e@(AstLetNoEscape rec binds bd)
      | any (\(AstBind b _) -> binderIdent b == f) binds = pure (e, 0)
      | otherwise = do
          (binds', n0) <- goBinds binds
          (body', n1) <- go bd
          pure (AstLetNoEscape rec binds' body', n0 + n1)
    go (AstTick s bd) = do
      (body', n) <- go bd
      pure (AstTick s body', n)
    goAlt (AstAlt c bs r) = do
      (r', n) <- go r
      pure (AstAlt c bs r', n)
    goBinds [] = pure ([], 0)
    goBinds (AstBind b rhs : rest) = do
      (rhs', n0) <- goRhs rhs
      (rest', n1) <- goBinds rest
      pure (AstBind b rhs' : rest', n0 + n1)
    goRhs rhs@AstClosure{} = do
      (b', n) <- go (closureBody rhs)
      pure (rhs { closureBody = b' }, n)
    goRhs rhs = pure (rhs, 0)
    beta [] [] e = Right e
    beta (p : ps) (a : as) e = betaArg p a e >>= beta ps as
    beta _ _ _ = Left "REF join arity disagrees at use site"
    betaArg p a e = substVarOcc (binderIdent p) a e
-- | Beta-substitute one formal with its actual throughout a join body.
-- Formals occur only as argument atoms (never as scrutinees, which are
-- always applications); a formal in function position takes the
-- variable actual, and a literal actual there refuses.
substVarOcc :: AstIdent -> AstArg -> AstExpr -> Either String AstExpr
substVarOcc p a = go
  where
    go (AstApp g args)
      | g == p = case a of
          AstVar v -> Right (AstApp v (map goA args))
          AstLitArg _ -> Left "REF join formal escapes as a function"
      | otherwise = Right (AstApp g (map goA args))
    go (AstCon c args reps) = Right (AstCon c (map goA args) reps)
    go (AstOp op args reps ty) = Right (AstOp op (map goA args) reps ty)
    go (AstCase scrut b typ alts) = do
      scrut' <- go scrut
      alts' <- mapM goAlt alts
      Right (AstCase scrut' b typ alts')
    go (AstLet rec binds body) = do
      binds' <- mapM goBind binds
      body' <- go body
      Right (AstLet rec binds' body')
    go (AstLetNoEscape rec binds body) = do
      binds' <- mapM goBind binds
      body' <- go body
      Right (AstLetNoEscape rec binds' body')
    go (AstTick s body) = AstTick s <$> go body
    go e@(AstLit _) = Right e
    goA (AstVar v) | v == p = a
    goA x = x
    goAlt (AstAlt c bs r) = AstAlt c bs <$> go r
    goBind (AstBind b rhs) = AstBind b <$> goRhs rhs
    goRhs rhs@AstClosure{} = (\b' -> rhs { closureBody = b' }) <$> go (closureBody rhs)
    goRhs rhs = Right rhs
-- | Whether an identifier occurs anywhere (binders or uses, any
-- position), for join escape and recursion checks.
mentions :: AstIdent -> AstExpr -> Bool
mentions v e = case e of
  AstApp f args -> f == v || any (mentionsArg v) args
  AstCon _ args _ -> any (mentionsArg v) args
  AstOp _ args _ _ -> any (mentionsArg v) args
  AstCase scrut b _typ alts -> mentions v scrut || binderIdent b == v
    || any (\(AstAlt _ bs r) -> any ((== v) . binderIdent) bs || mentions v r) alts
  AstLet _ binds body -> any (mentionsBind v) binds || mentions v body
  AstLetNoEscape _ binds body -> any (mentionsBind v) binds || mentions v body
  AstLit _ -> False
  AstTick _ body -> mentions v body
  where
    mentionsArg w (AstVar u) = u == w
    mentionsArg _ _ = False
    mentionsBind w (AstBind b rhs) = binderIdent b == w || mentionsRhs w rhs
    mentionsRhs w rhs@AstClosure{} = mentions w (closureBody rhs)
    mentionsRhs _ _ = False
-- | Node count for the inline blowup guard. Constructor-static
-- right-hand sides count their atoms; the old catch-all returned the
-- enclosing expression itself and diverged.
countNodes :: AstExpr -> Int
countNodes e = case e of
  AstApp _ args -> 1 + length args
  AstCon _ args _ -> 1 + length args
  AstOp _ args _ _ -> 1 + length args
  AstCase scrut _ _ alts -> 1 + countNodes scrut + sum [countNodes r | AstAlt _ _ r <- alts]
  AstLet _ binds body -> 1 + sum [countNodesRhs rhs | AstBind _ rhs <- binds] + countNodes body
  AstLetNoEscape _ binds body -> 1 + sum [countNodesRhs rhs | AstBind _ rhs <- binds] + countNodes body
  AstLit _ -> 1
  AstTick _ body -> 1 + countNodes body
  where
    countNodesRhs rhs@AstClosure{} = countNodes (closureBody rhs)
    countNodesRhs (AstConRhs _ _ args _) = 1 + length args
-- | Occurrence count capped at @bound + 1@: the exact 'countNodes'
-- result when it fits the bound, @bound + 1@ otherwise, in O(bound)
-- time. Shared subtrees are unfolded per occurrence exactly like
-- 'countNodes', but each visited node spends one fuel unit and
-- exhaustion fails closed, so a cascading join diamond reports past
-- the bound after O(bound) visits instead of O(2^N). Every refusal
-- path must count through this cap, never through 'countNodes'
-- directly (See Note [Join-inline budget]).
countNodesUpTo :: Int -> AstExpr -> Int
countNodesUpTo bound top = case go bound top of
  Just (_, n) -> n
  Nothing -> bound + 1
  where
    go :: Int -> AstExpr -> Maybe (Int, Int)
    go fuel _ | fuel <= 0 = Nothing
    go fuel e = case e of
      AstApp _ args -> Just (fuel - 1, 1 + length args)
      AstCon _ args _ -> Just (fuel - 1, 1 + length args)
      AstOp _ args _ _ -> Just (fuel - 1, 1 + length args)
      AstLit _ -> Just (fuel - 1, 1)
      AstTick _ body -> do
        (fuel1, sz) <- go (fuel - 1) body
        pure (fuel1, 1 + sz)
      AstCase scrut _ _ alts -> do
        (fuel1, ssz) <- go (fuel - 1) scrut
        (fuel2, asz) <- goAlts fuel1 alts
        pure (fuel2, 1 + ssz + asz)
      AstLet _ binds body -> do
        (fuel1, bsz) <- goBinds (fuel - 1) binds
        (fuel2, bodysz) <- go fuel1 body
        pure (fuel2, 1 + bsz + bodysz)
      AstLetNoEscape _ binds body -> do
        (fuel1, bsz) <- goBinds (fuel - 1) binds
        (fuel2, bodysz) <- go fuel1 body
        pure (fuel2, 1 + bsz + bodysz)
    goAlts fuel [] = Just (fuel, 0)
    goAlts fuel (AstAlt _ _ r : rest) = do
      (fuel1, sz) <- go fuel r
      (fuel2, acc) <- goAlts fuel1 rest
      pure (fuel2, sz + acc)
    goBinds fuel [] = Just (fuel, 0)
    goBinds fuel (AstBind _ rhs : rest) = do
      (fuel1, sz) <- goRhs fuel rhs
      (fuel2, acc) <- goBinds fuel1 rest
      pure (fuel2, sz + acc)
    goRhs fuel _ | fuel <= 0 = Nothing
    goRhs fuel rhs@AstClosure{} = do
      (fuel1, sz) <- go (fuel - 1) (closureBody rhs)
      pure (fuel1, sz)
    goRhs fuel (AstConRhs _ _ args _) = Just (fuel - 1, 1 + length args)
unboxedCaseConstructor :: AstConstructor -> Bool
unboxedCaseConstructor (AstConstructor con tc tag arity (UnboxedLayout "tuple")) =
  tag == 1 && case unboxedTupleName arity of
    Just (conName, tcName) -> canonical ConstructorEntity conName con
      && canonical TyconEntity tcName tc
    Nothing -> False
unboxedCaseConstructor _ = False
-- | Canonical unboxed-tuple constructor/tycon names by arity: @0@ is the
-- unit @(##)@\/@Unit#@, @1@ is @MkSolo#@\/@Solo#@, and @n >= 2@ is the
-- @(#,@-commas-@#)@\/@Tuple<n>#@ family. Negative arities admit nothing.
unboxedTupleName :: Integer -> Maybe (String, String)
unboxedTupleName n
  | n == 0 = Just ("(##)", "Unit#")
  | n == 1 = Just ("MkSolo#", "Solo#")
  | n >= 2 = Just ("(#" ++ replicate (fromInteger n - 1) ',' ++ "#)", "Tuple" ++ show n ++ "#")
  | otherwise = Nothing

-- Source preorder allocates one ResumeBlock per case, not per branch.
-- Primitive-typed cases on primop scrutinees evaluate inline and own
-- no resume: only application scrutinees suspend. See Note [Nested
-- data dispatch with multi-save resumes].
-- Note [Non-application scrutinees in the REF case lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The suspend protocol (publish saved roots and the continuation Info,
-- then enter the scrutinee through 'callCode') only admits scrutinees
-- that can be ENTERED: applications (including the nullary @AstApp f
-- []@ a @case x of ...@ over an already-bound variable or unforced
-- argument produces) and the tag-read primop, which suspends exactly
-- like one (see Note [Tag-conversion primop family]). Every other
-- scrutinee shape evaluates WITHOUT suspension, inline in the current
-- method, so the case owns no resume and contributes no 'Point'. Three
-- families admit this inline treatment, each fail-closed on its exact
-- contract ('inlineDirectScrut'):
--
-- * A word literal under @PrimAlt@: the constant stages into the case
--   binder word local (or is discarded for a void binder with a single
--   @DEFAULT@ arm) and dispatches through the established
--   'primDispatch' window. Non-word literals refuse.
--
-- * A saturated constructor under @AlgAlt@\/@MultiAlt@ with a void case
--   binder and a single matching data alternative (or a lone
--   @DEFAULT@): the value is already present, so each alternative
--   binder wires directly to its constructor argument atom and control
--   continues in the arm. The void case binder is load-bearing: a
--   non-void binder would name a constructor value that is never
--   materialized, so it refuses. Multi-alternative dispatch on a known
--   constructor refuses the same way (case-of-known-constructor
--   elimination belongs to an upstream pass, not this lane).
--
-- * An empty-array allocation (@newArray#@\/@newSmallArray#@ with a
--   static @0@ size) under a single @Solo#@-family @MultiAlt@
--   alternative: the allocation evaluates inline to a fresh @HsArray@
--   (the @FNew@\/@dup@\/@<init>(I)V@ window the finished-method gate
--   already admits for @MVar@) and binds the unlifted component. Only
--   the empty size admits: a nonzero or dynamic size needs a fill the
--   admitted opcode allowlist cannot express (@HsArray.newFilled@
--   would need a @FinishedMethod@ allowlist addition, which this lane
--   does not own), so it refuses with its own diagnostic instead of
--   miscompiling. Every other state primop (@newByteArray#@,
--   @readSmallArray#@, @unpackClosure#@, ...) refuses with the
--   established scrutinee diagnostic.
--
-- Anything else (@AstCase@, @AstLet@, @AstTick@, unadmitted primops,
-- ill-typed combinations) keeps refusing with the established
-- scrutinee diagnostic: case-of-case in scrutinee position needs
-- handling no lane provides (pinned by the small-join bounded-RSS
-- legs), and genuinely effectful or ill-typed scrutinees stay out.
-- Unlifted binders ride the reference lane (see
-- 'ModuleParkedInputLower'): a @Solo#@ component or an unboxed-tuple
-- field of @[unlifted]@ representation loads and stores as a reference,
-- exactly like a lifted one.
-- | Scrutinees that evaluate without suspension (see Note
-- [Non-application scrutinees in the REF case lane]). The probe
-- ('points'), the representation proof ('validateSourceOn') and the
-- emitter ('emitS') agree on exactly this predicate: probe-inline is a
-- superset of proof-admit (the proof refines with table and
-- representation checks), so lowering only ever sees proved shapes.
inlineDirectScrut :: AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> Bool
inlineDirectScrut scrut binder typ alts = case (typ, scrut) of
  (PrimAlt _, AstLit _) -> True
  -- A known constructor under a single matching data alternative (or
  -- a lone @DEFAULT@): the void case binder is proven separately in
  -- 'validateSourceOn', so the probe stays a conservative shape gate
  -- while the proof owns the precise refusal.
  (AlgAlt _, AstCon con _ _) -> singleKnownOrDefault con
  (MultiAlt _, AstCon con _ _) -> singleKnownOrDefault con
  (MultiAlt _, AstOp (PrimOp op) _ _ _) | isArrayNewOp op ->
    arrayNewShape scrut binder typ alts
  _ -> False
  where
    singleKnownOrDefault con = case alts of
      [AstAlt (DataAlt c) _ _] -> c == con
      [AstAlt DefaultAlt [] _] -> True
      _ -> False
-- | Empty-array allocation shape: @newArray#@\/@newSmallArray#@ with a
-- static @0@ size, an erased state token and a lifted element,
-- scrutinized under a single @Solo#@-family alternative binding one
-- unlifted component. Argument representation and constructor-table
-- proofs live in 'validateSourceOn'; this predicate is the shared
-- syntactic gate the probe, the proof and the emitter agree on.
arrayNewShape :: AstExpr -> AstBinder -> AstAltType -> [AstAlt] -> Bool
arrayNewShape scrut binder typ alts = case (scrut, typ, alts) of
  (AstOp (PrimOp op) [sizeArg, initArg, stateArg] [AstRep "unlifted"] Nothing,
   MultiAlt n, [AstAlt (DataAlt con) bs _])
    | isArrayNewOp op
    , sizeIsEmpty sizeArg
    , isInitVar initArg
    , stateArg == AstVar voidPrimIdentity
    , binderReps binder == [AstRep "unlifted"]
    , length bs == fromInteger n
    , all ((== [AstRep "unlifted"]) . binderReps) bs
    , Just (conName, _) <- unboxedTupleName n
    , canonical ConstructorEntity conName con -> True
  _ -> False
  where
    sizeIsEmpty (AstLitArg l) = staticWordLiteral l == Right 0
    sizeIsEmpty _ = False
    isInitVar (AstVar v) = v /= voidPrimIdentity
    isInitVar _ = False
-- | Array allocation primops admitted inline (see Note [Non-application
-- scrutinees in the REF case lane]). The runtime already models both
-- as @HsArray@ allocation-plus-fill ('HsArray.newFilled'); the lane
-- admits only the empty size its admitted opcodes can express.
isArrayNewOp :: String -> Bool
isArrayNewOp op = op == "newArray#" || op == "newSmallArray#"
data Point = Point AstExpr [AstIdent] Int deriving (Eq, Show)
points :: AstExpr -> Either String [Point]
points e = case e of
  AstCase scrut b typ alts -> do
    unless (not (null alts)) (Left "REF case has no alternatives")
    case typ of
      PrimAlt _ -> case scrut of
        -- A tag read suspends to evaluate its lifted operand (see Note
        -- [Tag-conversion primop family]); every other admitted word
        -- primop evaluates inline with no resume.
        AstOp (PrimOp op) [operand] _ _ | isDataToTagOp op -> do
          checkTagOperand operand
          savedPoints b 1 alts
        AstOp (PrimOp op) _ _ _ | isJust (lookupPrim op) ->
          concat <$> mapM (\(AstAlt _ _ r) -> points r) alts
        -- A literal scrutinee is already a value (see Note
        -- [Non-application scrutinees in the REF case lane]): no
        -- suspension, no resume.
        AstLit _ ->
          concat <$> mapM (\(AstAlt _ _ r) -> points r) alts
        _ -> do
          incoming <- primIncoming typ alts
          checkAppScrut scrut
          savedPoints b incoming alts
      _ -> case scrut of
        -- A tag write is pure: an algebraic case over one dispatches
        -- inline with no resume (see Note [Tag-conversion primop family]).
        AstOp (PrimOp op) _ _ _ | isTagToEnumOp op ->
          concat <$> mapM (\(AstAlt _ _ r) -> points r) alts
        -- A known constructor or an empty-array allocation evaluates
        -- without suspension (see Note [Non-application scrutinees in
        -- the REF case lane]): no resume.
        _ | inlineDirectScrut scrut b typ alts ->
          concat <$> mapM (\(AstAlt _ _ r) -> points r) alts
        _ -> do
          incoming <- case typ of
            AlgAlt tc | canonical TyconEntity "List" tc -> do
              unless (case alts of
                  [AstAlt DefaultAlt [] _] -> True
                  [AstAlt (DataAlt left) _ _,AstAlt (DataAlt right) _ _] ->
                    (canonical ConstructorEntity "[]" left && canonical ConstructorEntity ":" right)
                    || (canonical ConstructorEntity ":" left && canonical ConstructorEntity "[]" right)
                  _ -> False) (Left "REF List case needs exhaustive []/: or one default")
              Right 1
            AlgAlt tc | canonical TyconEntity "Int" tc -> do
              unless (case alts of
                [AstAlt (DataAlt con) [field] _] -> canonical ConstructorEntity "I#" con && binderReps field == [AstRep "int"]
                _ -> False) (Left "Int case needs exactly one source I# INT field")
              Right 1
            -- A single DEFAULT alternative dispatches on no constructor:
            -- the scrutinee is evaluated for effect and control falls
            -- through whatever the algebraic type constructor is. The
            -- lowering already shares this shape (branches bind nothing,
            -- dispatch emits no checkcast); only this probe and the
            -- incoming-representation check still assumed the List/Int
            -- families. Any data alternative still needs its family's
            -- dispatch and field unpacking.
            AlgAlt _ | all isDefaultAlt alts -> Right 1
            AlgAlt _ -> generalAlgIncoming alts
            MultiAlt n -> generalMultiIncoming n alts
            _ -> Left "REF case type is outside the bounded family"
          checkAppScrut scrut
          savedPoints b incoming alts
  AstApp{} -> Right []
  AstCon{} -> Right []
  -- A tag write in tail position is pure (see Note [Tag-conversion
  -- primop family]): no resume, on the same footing as an application
  -- or constructor terminal.
  AstOp (PrimOp op) _ _ _ | isTagToEnumOp op -> Right []
  _ -> Left "REF case body contains unsupported control flow"
  where
    isDefaultAlt (AstAlt DefaultAlt [] _) = True
    isDefaultAlt _ = False
    checkAppScrut scrut = unless (case scrut of AstApp{} -> True; _ -> False)
      (Left "REF case scrutinee is not an application")
    -- A tag read enters exactly one lifted source variable (see Note
    -- [Tag-conversion primop family]); representation proof lives in
    -- 'validateSourceOn', which owns the scope.
    checkTagOperand (AstVar v) | v /= voidPrimIdentity = Right ()
    checkTagOperand _ = Left "REF dataToTag operand is not a lifted source variable outside the producer scope"
    savedPoints bndr incoming alts = do
      let saved = ordNubIdent (concat [filter (`notElem` (binderIdent bndr : map binderIdent bs)) (free r)
                              | AstAlt _ bs r <- alts])
      rest <- concat <$> mapM (\(AstAlt _ _ r) -> points r) alts
      -- The resume prologue extracts the delivered banks before popping
      -- saved values (see Note [Nested data dispatch with multi-save
      -- resumes]), so saved sets of any size admit and case binders
      -- may be used in resume bodies. The saved/liveness agreement is
      -- enforced at lowering against the layout claims.
      pure (Point e saved incoming : rest)

isInt :: AstAltType -> Bool
isInt (AlgAlt tc) = canonical TyconEntity "Int" tc
isInt _ = False
-- | Tag-write terminals per body: at most one owns the method tail
-- (see Note [Tag-conversion primop family]). A terminal owns its
-- method tail alone, so its fixed @tagBox@ labels stay unique; a
-- second terminal would share an inline region and collide (the
-- finished-method gate would refuse the duplicate loudly, so the lane
-- declines first with its own diagnostic). Scrutinee tag writes are
-- counted separately ('countTagScruts').
countTagTerminals :: AstExpr -> Int
countTagTerminals e = case e of
  AstCase scrut _ _ alts -> countScrutinee scrut + sum [countTagTerminals rhs | AstAlt _ _ rhs <- alts]
  AstOp (PrimOp op) _ _ _ | isTagToEnumOp op -> 1
  AstOp {} -> 0
  AstApp {} -> 0
  AstCon {} -> 0
  AstLit {} -> 0
  AstLet _ binds body -> sum [countTagTerminals (bodyOf rhs) | AstBind _ rhs <- binds] + countTagTerminals body
  AstLetNoEscape _ binds body -> sum [countTagTerminals (bodyOf rhs) | AstBind _ rhs <- binds] + countTagTerminals body
  AstTick _ body -> countTagTerminals body
  where
    countScrutinee (AstOp (PrimOp op) _ _ _) | isTagToEnumOp op = 0
    countScrutinee s = countTagTerminals s
-- | Tag-write scrutinees per body: at most one owns its dispatch (see
-- Note [Tag-conversion primop family]). A scrutinee dispatch owns the
-- dedicated @tagAltN@ labels of its method; a second one would share
-- them (the finished-method gate would refuse the duplicate loudly,
-- so the lane declines first with its own diagnostic).
countTagScruts :: AstExpr -> Int
countTagScruts e = case e of
  AstCase scrut _ _ alts -> countScrutinee scrut + sum [countTagScruts rhs | AstAlt _ _ rhs <- alts]
  AstOp {} -> 0
  AstApp {} -> 0
  AstCon {} -> 0
  AstLit {} -> 0
  AstLet _ binds body -> sum [countTagScruts (bodyOf rhs) | AstBind _ rhs <- binds] + countTagScruts body
  AstLetNoEscape _ binds body -> sum [countTagScruts (bodyOf rhs) | AstBind _ rhs <- binds] + countTagScruts body
  AstTick _ body -> countTagScruts body
  where
    countScrutinee (AstOp (PrimOp op) _ _ _) | isTagToEnumOp op = 1
    countScrutinee s = countTagScruts s

-- | @dataToTag#@-family scrutinee operators per body, in source order.
-- Each owns a suspend resume plus a case-binder word local. See Note
-- [Decline multi-dataToTag in REF case].
dataToTagScrutOps :: AstExpr -> [String]
dataToTagScrutOps e = case e of
  AstCase scrut _ _ alts -> scrutOps scrut ++ concat [dataToTagScrutOps rhs | AstAlt _ _ rhs <- alts]
  AstOp {} -> []
  AstApp {} -> []
  AstCon {} -> []
  AstLit {} -> []
  AstLet _ binds body -> concat [dataToTagScrutOps (bodyOf rhs) | AstBind _ rhs <- binds] ++ dataToTagScrutOps body
  AstLetNoEscape _ binds body -> concat [dataToTagScrutOps (bodyOf rhs) | AstBind _ rhs <- binds] ++ dataToTagScrutOps body
  AstTick _ body -> dataToTagScrutOps body
  where
    scrutOps (AstOp (PrimOp op) _ _ _) | isDataToTagOp op = [op]
    scrutOps s = dataToTagScrutOps s

-- | A body declines when it holds more than one tag-read scrutinee and
-- any of them is @dataToTagLarge#@ (see Note [Decline multi-dataToTag in
-- REF case]).
multiLargeDataToTag :: AstExpr -> Bool
multiLargeDataToTag body = length ops > 1 && "dataToTagLarge#" `elem` ops
  where ops = dataToTagScrutOps body

-- Note [Decline multi-dataToTag in REF case]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Derived @Eq@ on a large nullary-enum newtype (pixel
-- @codeGen/should_run:cgrun056@) emits two nested @dataToTagLarge#@
-- scrutinees whose resumes both save the same word. The finished-method
-- gate then refuses the method ("collection method bindings are not
-- distinct full identities") although Java @AssembleExecutable@ runs it
-- correctly. The lane declines such bodies up front so they fall to the
-- general path. A single @dataToTag#@-family scrutinee, @tagToEnum#@
-- bodies, and the nested @dataToTagSmall#@/@dataToTag#@ derived-Eq pair
-- pinned by @ModuleRefCaseLowerCheck@ ("tag worker is supported") stay
-- admitted: that check is owned by another slice and has no observed
-- finished-gate failure.

caseResumeLayout :: AstDoc -> LM.Identity -> Either String [(Int,Int,Int)]
caseResumeLayout doc ident | fpFmaCallShape doc ident || doubleFmaCallShape doc ident = Right [(0,0,0)]
caseResumeLayout doc ident | fpFmaShape doc ident = Right []
caseResumeLayout doc ident | boxedDoubleCaseShape doc ident = Right [(1,0,0)]
caseResumeLayout doc ident | boxedFpCaseShape doc ident = Right []
caseResumeLayout doc ident | closedLiteralCafShape doc ident = Right []
caseResumeLayout doc ident | Right _ <- constructorPlan doc ident = Right []
-- The sequencing spine lays out one triple per site in depth-first
-- order (parent sites inline with their sat sub-spines). Established
-- families keep priority: this branch runs only when none engaged.
caseResumeLayout doc ident | schedSeqShape doc ident = schedSeqLayout doc ident
caseResumeLayout doc ident = do
  (_,rhs) <- maybe (Left "REF case source binding missing") Right (source doc ident)
  unless (caseShape doc ident) (Left "REF case source shape does not engage")
  inlined <- refBodyOf doc ident
  let rhsInlined = setBody rhs inlined
  validateSourceOn doc rhsInlined inlined
  ps <- points inlined
  let wordsSaved = wordLocalsOn (argsOf rhs) inlined
  let layout = [(incoming,length [v | v <- saved,v `notElem` wordsSaved],length [v | v <- saved,v `elem` wordsSaved]) | Point _ saved incoming <- ps]
  if entryKind rhs == Thunk then do
    unless (layout == [(1,0,0),(1,0,1)] && all (\(Point e _ _) -> case e of AstCase _ _ typ _ -> isInt typ; _ -> False) ps)
      (Left "boxed Int CAF requires exactly two cases and one saved outer word")
    else pure ()
  pure layout

-- | Source-owned private descriptors for the sequencing spine: one
-- FUNCTION row per sat action plus the trampoline and pop-catch rows
-- per @catch#@ terminal, in deterministic traversal order. Every
-- other family carries no private rows here (closed lets ride
-- 'bodyAltPrivateInfos' instead), so consumers see exactly the rows
-- 'caseMethodInfos' appends after the entry and resume rows.
casePrivateInfos :: AstDoc -> LM.Identity -> Either String [MethodInfo]
casePrivateInfos doc ident
  | schedSeqShape doc ident = do
      base <- sourceLabel doc ident
      layout <- caseResumeLayout doc ident
      (_, _, privates) <- schedPrivateRows doc ident base (length layout)
      pure privates
  | otherwise = pure []

-- | Source-owned entry and return-point descriptors. Consumers compare
-- placement claims to these exact descriptors before using the tables.
caseMethodInfos :: AstDoc -> LM.Identity -> Either String [MethodInfo]
caseMethodInfos doc ident | fpFmaCallShape doc ident || doubleFmaCallShape doc ident = do
  label <- sourceLabel doc ident
  pure [MethodInfo (fromInteger label) Thunk ("b"++show label) 0 0 0 0 0 False
       ,MethodInfo (fromInteger (label+1)) ReturnPoint ("b"++show (label+1)) 1 1 0 0 0 False]
caseMethodInfos doc ident | fpFmaShape doc ident = do
  label <- sourceLabel doc ident
  pure [MethodInfo (fromInteger label) Function ("b"++show label) 3 3 0 0 0 False]
caseMethodInfos doc ident | closedLiteralCafShape doc ident = do
  expectedLabel <- sourceLabel doc ident
  plan <- closedLiteralCafPlan doc ident
  pure [closedLiteralCafEntryInfo plan expectedLabel]
caseMethodInfos doc ident | schedSeqShape doc ident = do
  (_,rhs) <- maybe (Left "REF case source binding missing") Right (source doc ident)
  layout <- caseResumeLayout doc ident
  base <- sourceLabel doc ident
  (_, _, privates) <- schedPrivateRows doc ident base (length layout)
  let entry = MethodInfo (fromInteger base) (entryKind rhs) ("b"++show base) (length (argsOf rhs)) (length [() | b <- argsOf rhs,binderReps b == [AstRep "int"]])
        (length [() | b <- argsOf rhs,binderReps b == [AstRep "lifted"]]) 0 0 False
      resumes = [MethodInfo (fromInteger label) ReturnPoint ("b"++show label) incoming 0 incoming savedW saved False
        | (label,(incoming,saved,savedW)) <- zip [base+1..] layout]
  pure (entry:resumes++privates)
caseMethodInfos doc ident = do
  (_,rhs) <- maybe (Left "REF case source binding missing") Right (source doc ident)
  layout <- caseResumeLayout doc ident
  base <- sourceLabel doc ident
  let entry = MethodInfo (fromInteger base) (entryKind rhs) ("b"++show base) (length (argsOf rhs)) (length [() | b <- argsOf rhs, case binderReps b of [r] -> isWordRep r; _ -> False])
        (length [() | b <- argsOf rhs,binderReps b == [AstRep "lifted"]]) 0 0 False
      resumes = [MethodInfo (fromInteger label) ReturnPoint ("b"++show label) incoming 0 incoming savedW saved False
        | (label,(incoming,saved,savedW)) <- zip [base+1..] layout]
  pure (entry:resumes)

-- | Source-owned private count for the sequencing spine: one row per
-- sat action plus two rows (trampoline + pop-catch) per @catch#@
-- terminal. Derived from the source walk only, never from labels, so
-- 'sourceLabel' can reserve private rows without recursing through
-- 'casePrivateInfos'.
schedPrivateCount :: AstDoc -> LM.Identity -> Either String Int
schedPrivateCount doc ident = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  (sites, tailV) <- walkSites doc 0 (map binderIdent (argsOf rhs)) (argsOf rhs) (bodyOf rhs)
  let sats = concatMap collectSats sites
      tails = collectCatches sites tailV
  pure (length sats + 2 * length tails)
  where
    collectSats site = case schedScrut site of
      ScrutLetSat sat sub _ -> sat : concatMap collectSats sub
      _ -> []
    collectCatches sites topTail =
      concatMap (\site -> case schedScrut site of
        ScrutLetSat _ sub subTail -> collectCatches sub subTail
        _ -> []) sites
      ++ case topTail of TailCatch{} -> [topTail]; _ -> []

-- | Source-bound scheduling-spine scopes, one per flat resume site in
-- layout order, derived from the AST, liveness and the placed infos
-- only. Each scope carries the full canonical owner identity, the
-- exact canonical resume info, the LIFO payload pop locals (reverse
-- source-saved order mapped to source slots) and the ordered incoming
-- bindings (a plain REF stage, or the existing @Con$R1@ projection
-- for MVar enters plus the entered-local alias). Dead or VOID-erased
-- results bind nothing. The placed info must agree: @saved_r@ equals
-- the vector length and @incoming_r@ admits the bindings (0 forces
-- @[]@). No liveness framework beyond the site free-variable sets the
-- emitter already uses.
caseSpineScopes :: AstDoc -> LM.Identity -> Either String [SpineMethodScope]
caseSpineScopes doc ident = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  unless (schedSeqShape doc ident) (Left "scheduling spine scope needs the sequencing family")
  (sites, tailV) <- walkSites doc 0 (map binderIdent (argsOf rhs)) (argsOf rhs) (bodyOf rhs)
  base <- sourceLabel doc ident
  infos <- caseMethodInfos doc ident
  let flat = flatSpineSites sites
      allIds = ordNubIdent (map binderIdent (argsOf rhs) ++ schedTreeBinders sites)
      schedEnv = zip allIds [2..]
      -- Live-after sets in one reverse pass: @sufFrees@ carries the
      -- ordered unique free set of each suffix, so site @i@ reuses its
      -- successor suffix instead of rescanning it, giving @O(f * l)@
      -- for @f@ sites of @l@ live binders instead of @O(f^2)@ rescans
      -- plus a 'nub' per site; the listed order matches the old
      -- suffix-concat 'nub' exactly.
      tailFreesHere = schedTailFrees tailV
        ++ concat [schedTailFrees st | st <- allSubTails]
      sufFrees = drop 1
        (scanr (\site acc -> ordNubIdent (schedSiteFrees site ++ acc)) [] flat)
      liveAfters = [ordNubIdent (suf ++ tailFreesHere) | suf <- sufFrees]
      allSubTails = subTails sites
      subTails = concatMap (\site -> case schedScrut site of
        ScrutLetSat _ sub subTail -> subTail : subTails sub
        _ -> [])
  unless (length infos >= 1 + length flat) (Left "scheduling spine scope count disagrees with placed infos")
  mapM (one schedEnv base) (zip [0 :: Int ..] (zip3 flat liveAfters (take (length flat) (drop 1 infos))))
  where
    slotOf env v = maybe (Left "scheduling spine local has no source slot") Right (lookup v env)
    one env start (j, (site, live, info)) = do
      unless (miKind info == ReturnPoint) (Left "scheduling spine scope info is not a resume")
      unless (miName info == "b" ++ show (start + 1 + toInteger j)
          && miIndex info == fromInteger (start + 1 + toInteger j))
        (Left "scheduling spine scope label disagrees with source block allocation")
      savedSlots <- mapM (slotOf env) (reverse (schedSaved site))
      incoming <- spineIncoming env live site
      unless (miSavedR info == length savedSlots && miSavedW info == 0)
        (Left "scheduling spine scope saved lanes disagree with placed info")
      unless (if miIncomingR info == 0 then null incoming else length incoming <= 2)
        (Left "scheduling spine scope incoming lanes disagree with placed info")
      pure (SpineMethodScope ident info (length savedSlots) (ordNub (savedSlots ++ map incomingSlot incoming ++ liveSlots live env)) savedSlots incoming)
    liveSlots live env = [slot | v <- live, Just slot <- [lookup v env]]
    spineIncoming env live site = case (schedScrut site, schedCase site) of
      (ScrutLetSat sat _ _, _) ->
        let binder = schedSatBinder sat
        in if binder `elem` live then (:[]) . SpineRef <$> slotOf env binder else pure []
      (ScrutMVarEnter _, AstCase _ _ _ [AstAlt _ [field] _]) -> do
        proj <- if binderIdent field `elem` live
          then (:[]) . SpineMVar <$> slotOf env (binderIdent field) else pure []
        alias <- case schedCase site of
          AstCase _ b _ _ | binderReps b /= [], binderIdent b `elem` live ->
            (:[]) . SpineRef <$> slotOf env (binderIdent b)
          _ -> pure []
        pure (proj ++ alias)
      (_, AstCase _ b _ [AstAlt _ bs _]) ->
        mapM (fmap SpineRef . slotOf env . binderIdent)
          [x | x <- b : bs, binderReps x /= [], binderIdent x `elem` live]
      _ -> Left "scheduling spine resume source is not a single-alternative case"

-- | Envelope fan-out over requested bindings: one scope vector per
-- sequencing-spine binding in request order. Bindings outside the
-- sequencing family (including absent bindings, which carry no sched
-- sites) contribute no scopes; genuine derivation errors refuse as
-- @Left@.
requestSpineScopes :: AstDoc -> [LM.Identity] -> Either String [SpineMethodScope]
requestSpineScopes doc idents = concat <$> mapM one idents
  where
    one ident
      | schedSeqShape doc ident = caseSpineScopes doc ident
      | otherwise = Right []

sourceLabel :: AstDoc -> LM.Identity -> Either String Integer
sourceLabel doc wanted = go 0 (astItems doc)
  where
    go _ [] = Left "REF case binding is absent from source placement"
    go next (item:rest) = case item of
      AstBindGroup _ [AstBind b rhs@AstClosure{}] -> do
        ident <- maybe (Left "REF source placement lacks full identity") Right (key (binderIdent b))
        count <- case closedLetSource doc ident of
          Right plan -> pure (length (closedLetMethods plan))
          -- Sequencing-driver lanes mirror the coordinator placement
          -- reservation in 'skeletonPlacement' exactly: a run
          -- continuation owns its entry plus two resume blocks, the
          -- driver owns its entry plus four resume blocks per proven
          -- worker level, and the unit continuation owns its entry
          -- plus one resume block. These guards precede the
          -- sequencing-spine and legacy walks, matching the placement
          -- guard order ahead of the supported-case skeleton.
          Left _ | mainRunContinuationShape doc ident -> pure 3
          Left _ | mainWMainShape doc ident -> case mainWMainProof doc ident of
            Left why -> Left ("STM Main driver placement disagrees with source: " ++ why)
            Right proof -> pure (1 + 4 * length (mwmLevels proof))
          Left _ | mainMain1Shape doc ident -> pure 2
          Left _ | parkedInputShape doc ident -> do
            layout <- parkedBlockLayout doc ident
            privates <- parkedPrivateCount doc ident
            pure (1 + length layout + privates)
          Left _ | schedSeqShape doc ident -> do
            layout <- caseResumeLayout doc ident
            privates <- schedPrivateCount doc ident
            pure (1 + length layout + privates)
          Left _ -> case caseResumeLayout doc ident of
            Right resumes->pure (1+length resumes)
            Left _->if lexicalRouteIsStandalone doc ident
              then case deriveLexicalInfosWithMembers doc ident 0 of
                Right (infos, localFunctions)->pure (1+length infos+length localFunctions)
                Left _->pure (case bodyOf rhs of AstCase _ _ _ as -> 1+length as; _ -> 1)
              else pure (case bodyOf rhs of AstCase _ _ _ as -> 1+length as; _ -> 1)
        if ident == wanted then Right next else go (next+toInteger count) rest
      AstString{} -> go next rest
      AstBindGroup _ [AstBind _ AstConRhs{}] -> go next rest
      _ -> Left "REF source placement contains an unsupported top-level item"

-- Lexical locals and representation contracts come from binders and source
-- case products, never from invented wire call metadata or JVM local types.
-- | Word locals over an explicitly given formal list and body (the
-- inlined body after join elimination).
wordLocalsOn :: [AstBinder] -> AstExpr -> [AstIdent]
wordLocalsOn args body = [binderIdent b | b <- args ++ binders body, [rep] <- [binderReps b], isWordRep rep]
  where
    binders (AstCase scrut b _ as) = b : binders scrut ++ concat [bs ++ binders r | AstAlt _ bs r <- as]
    binders _ = []
-- | Locals materializing a value (any non-void representation). An
-- entry-only worker must stage at least one: a worker staging nothing
-- is a constant for another lane (see Note [Non-application
-- scrutinees in the REF case lane]). Unlifted components ride the
-- reference lane exactly like lifted ones, so they count.
valueLocalsOn :: [AstBinder] -> AstExpr -> [AstIdent]
valueLocalsOn args body = [binderIdent b | b <- args ++ binders body, not (null (binderReps b))]
  where
    binders (AstCase scrut b _ as) = b : binders scrut ++ concat [bs ++ binders r | AstAlt _ bs r <- as]
    binders _ = []
-- | Replace a closure body, keeping metadata; non-closures pass through.
setBody :: AstRhs -> AstExpr -> AstRhs
setBody rhs@AstClosure{} body = rhs { closureBody = body }
setBody rhs _ = rhs
-- | Word-level primop operations admitted for inline evaluation. Every
-- operation works on machine words (JVM longs); sub-word widths mask
-- (unsigned) or sign-extend (signed). Comparisons materialize @0@\/@1@
-- as @Int#@. Division, remainder and float primops are absent: they
-- need out-of-lane helpers and refuse loudly.
data WordPrimOp = WAdd | WSub | WMul | WEq | WNe | WLt | WLe | WGt | WGe
  | WULt | WULe | WUGt | WUGe | WAnd | WOr | WXor | WNot | WId | WPtrEq
  deriving (Eq, Show)
-- | Admitted word primops: name, arity, operand width bits and
-- signedness, result width bits and signedness, operation. Widths
-- follow GHC's primop types on the 64-bit machine model; @WId@ is a
-- bitwise identity with result narrowing (used for all same- and
-- narrowing conversions).
-- | Look up one admitted word primop by name.
lookupPrim :: String -> Maybe (Int, Int, Bool, Int, Bool, WordPrimOp)
lookupPrim op = lookup op [(name, (arity, ow, os, rw, rs, wop)) | (name, arity, ow, os, rw, rs, wop) <- primWordTable]
primWordTable :: [(String, Int, Int, Bool, Int, Bool, WordPrimOp)]
primWordTable =
  [ ("+#",2,64,True,64,True,WAdd), ("-#",2,64,True,64,True,WSub), ("*#",2,64,True,64,True,WMul)
  , ("==#",2,64,True,64,True,WEq), ("/=#",2,64,True,64,True,WNe)
  , ("<#",2,64,True,64,True,WLt), ("<=#",2,64,True,64,True,WLe)
  , (">#",2,64,True,64,True,WGt), (">=#",2,64,True,64,True,WGe)
  , ("plusWord#",2,64,False,64,False,WAdd), ("minusWord#",2,64,False,64,False,WSub), ("timesWord#",2,64,False,64,False,WMul)
  , ("plusWord64#",2,64,False,64,False,WAdd), ("minusWord64#",2,64,False,64,False,WSub), ("timesWord64#",2,64,False,64,False,WMul)
  , ("plusWord8#",2,8,False,8,False,WAdd), ("minusWord8#",2,8,False,8,False,WSub), ("timesWord8#",2,8,False,8,False,WMul)
  , ("andI#",2,64,True,64,True,WAnd), ("orI#",2,64,True,64,True,WOr)
  , ("xorI#",2,64,True,64,True,WXor), ("notI#",1,64,True,64,True,WNot)
  , ("eqWord#",2,64,False,64,True,WEq), ("neWord#",2,64,False,64,True,WNe)
  , ("ltWord#",2,64,False,64,True,WULt), ("leWord#",2,64,False,64,True,WULe)
  , ("gtWord#",2,64,False,64,True,WUGt), ("geWord#",2,64,False,64,True,WUGe)
  , ("intToInt64#",1,64,True,64,True,WId), ("intToWord64#",1,64,True,64,False,WId)
  , ("wordToWord64#",1,64,False,64,False,WId), ("wordToInt64#",1,64,False,64,True,WId)
  , ("int64ToInt#",1,64,True,64,True,WId), ("int64ToWord64#",1,64,True,64,False,WId)
  , ("word64ToInt64#",1,64,False,64,True,WId), ("word64ToWord#",1,64,False,64,False,WId)
  , ("int2Word#",1,64,True,64,False,WId), ("word2Int#",1,64,False,64,True,WId)
  , ("word64ToWord8#",1,64,False,8,False,WId), ("word64ToWord16#",1,64,False,16,False,WId)
  , ("word64ToWord32#",1,64,False,32,False,WId)
  , ("intToInt8#",1,64,True,8,True,WId), ("intToInt16#",1,64,True,16,True,WId)
  , ("intToInt32#",1,64,True,32,True,WId)
  , ("word8ToWord#",1,8,False,64,False,WId), ("word16ToWord#",1,16,False,64,False,WId)
  , ("word32ToWord#",1,32,False,64,False,WId)
  , ("int8ToInt#",1,8,True,64,True,WId), ("int16ToInt#",1,16,True,64,True,WId)
  , ("int32ToInt#",1,32,True,64,True,WId)
  -- | Reference-identity test on two lifted values, materialized as
  -- @Int#@ @0@\/@1@ through @java.util.Objects.equals@ (null-safe
  -- identity for closures without custom equality). Widths are
  -- meaningless for references; the inline evaluator ignores them.
  , ("reallyUnsafePtrEquality#",2,64,False,64,True,WPtrEq)
  ]
-- Note [Tag-conversion primop family]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Derived @Eq@ (and sibling small-ADT workers) compare nullary
-- constructors by tag. Pinned GHC emits two primops for this (the
-- DataToTag overview in @GHC.Tc.Instance.Class@ states @dataToTag#@
-- evaluates its argument, and @cgExpr@ in @GHC.StgToCmm.Expr@
-- evaluates the lifted argument with @cgIdApp@ then subtracts one
-- from the 1-based @Con.info@ tag, so tags are 0-based; verified
-- against the pinned oracle: @dataToTag# O == 0#@,
-- @dataToTag# I == 1#@, @(tagToEnum# 0# :: Bit) == O@,
-- @(tagToEnum# 1# :: Bit) == I@):
--
-- * @dataToTag[#Small][#Large] x@ takes one lifted variable and returns
--   @Int#@: the 0-based constructor index of the evaluated value.
--   Evaluation suspends exactly like an application scrutinee (a thunk
--   runs; a value returns at once): the case owns a resume with one
--   lifted incoming (the delivered value) and the resume computes
--   @info.tag - 1@ into the case binder word local. Reading the tag
--   inline would observe unevaluated closures, so the inline
--   primop-scrutinee path never admits this operator. The operand must
--   be a single lifted source variable (never @void#@, a word, or a
--   literal): globals enter through the static slot, locals through
--   their slot, exactly like the nullary-application enter.
-- * @tagToEnum# w@ takes one repeatable word operand (a word local or
--   a word literal, never a nested expression) and returns the lifted
--   enum value: pure, so both positions evaluate inline with no
--   resume. The result tycon annotation must declare every
--   constructor nullary with a unique in-range tag
--   ('tagEnumCases'); dispatch compares the word against @tag - 1@
--   per constructor and allocates through the established boxed
--   constructor path. A terminal produces the value with a
--   last-constructor fallthrough (the lane convention for unchecked
--   dispatch, matching 'primDispatch'); a case over it must dispatch
--   its tycon exactly (every constructor exactly once, no @DEFAULT@),
--   so coverage is total by construction. At most one scrutinee
--   dispatch and at most one terminal own a body ('countTagScruts',
--   'countTagTerminals'): the dedicated @tagAltN@ and @tagBoxN@ label
--   namespaces stay unique per method that way, where sharing the lane
--   @altN@ protocol would collide with an enclosing inline primop
--   dispatch. Non-nullary result tycons, missing annotations, and
--   unboxed layouts refuse.
--
-- Both operators key strictly on primop identity plus representation
-- and tycon-table structure, never on binding names: any worker with
-- this shape lowers, whether GHC named it @$c==@ or a hand-written
-- helper did. Anything else refuses fail-closed with its own
-- diagnostic: a second tag terminal or scrutinee in one body, a
-- non-variable tag-read operand, a non-local or non-word tag-write
-- operand, a missing annotation, a non-nullary or ambiguous tycon, an
-- inexact dispatch, or a non-lifted tag binder. See Note [Nested data
-- dispatch with multi-save resumes] for the suspend protocol the tag
-- read rides.
-- | Tag-read operators: the 0-based constructor-index family. All
-- three share one lowering (the info tag is authoritative in every
-- size class); the name only selects the family, never the semantics.
isDataToTagOp :: String -> Bool
isDataToTagOp op = op == "dataToTag#" || op == "dataToTagSmall#" || op == "dataToTagLarge#"
-- | Tag-write operator: the inverse constructor construction.
isTagToEnumOp :: String -> Bool
isTagToEnumOp op = op == "tagToEnum#"
-- | Nullary-enum proof for one @tagToEnum#@ result tycon: every
-- constructor of the tycon is declared with an empty field layout, a
-- unique in-range 1-based tag, and a matching declared tycon, returned
-- in tag order with 0-based indices. Anything else (fields, unboxed
-- layouts, missing/duplicate tags or tycons, an ambiguous tycon row)
-- refuses. See Note [Tag-conversion primop family].
tagEnumCases :: AstDoc -> AstIdent -> Either String [(AstIdent, Integer)]
tagEnumCases doc tycon = case [tags | AstTycon ti tags <- astTycons doc, ti == tycon] of
  [entries] -> do
    unless (not (null entries))
      (Left "REF tagToEnum result tycon declares no constructors outside the producer scope")
    rows <- mapM one entries
    unless (length (ordNub (map snd rows)) == length rows)
      (Left "REF tagToEnum constructor tags disagree outside the producer scope")
    pure (sortOn snd rows)
  _ -> Left "REF tagToEnum result tycon lacks a unique source declaration outside the producer scope"
  where
    one (con, tag) = do
      unless (tag >= 1 && tag <= 2147483647)
        (Left "REF tagToEnum constructor tag is out of range outside the producer scope")
      case [ty | AstConstructor ci ty _ _ _ <- astConstructors doc, ci == con] of
        [ty] | ty == tycon -> case [layout | AstConstructor ci _ _ _ layout <- astConstructors doc, ci == con] of
          [FieldReps []] -> Right (con, tag - 1)
          _ -> Left "REF tagToEnum constructor is outside the nullary-enum family outside the producer scope"
        _ -> Left "REF tagToEnum constructor lacks a unique matching tycon outside the producer scope"
-- | Incoming references for a general algebraic case: one lifted
-- scrutinee value. Alternatives are data alternatives over one type
-- constructor (at most one trailing @DEFAULT@); constructor identity
-- and tag agreement are proven in 'validateSourceOn', which owns the
-- constructor table.
generalAlgIncoming :: [AstAlt] -> Either String Int
generalAlgIncoming alts = do
  unless (not (null datas) && length defaults <= 1) (Left "REF case alternatives are outside data dispatch")
  mapM_ (\(AstAlt con _ _) -> case con of
    DataAlt _ -> Right ()
    _ -> Left "REF case alternatives are outside data dispatch") datas
  mapM_ (\(AstAlt _ bs _) -> unless (null bs)
    (Left "REF case default alternative carries binders")) defaults
  Right 1
  where
    (datas, defaults) = span isDataAlt alts
    isDataAlt (AstAlt (DataAlt _) _ _) = True
    isDataAlt _ = False
-- | Incoming references for an unboxed-tuple case: one bank slot per
-- lifted component (word components ride the word bank unstated, as
-- with void incoming). The single data alternative names the tuple
-- constructor of matching arity; non-lifted non-word components
-- (addresses, unlifted) refuse.
generalMultiIncoming :: Integer -> [AstAlt] -> Either String Int
generalMultiIncoming n alts = case alts of
  [AstAlt (DataAlt con) bs _] -> do
    (conName, _) <- maybe (Left "REF multi case is outside the tuple family") Right (unboxedTupleName n)
    unless (canonical ConstructorEntity conName con && length bs == fromInteger n)
      (Left "REF multi case does not prove its unboxed result lanes")
    unless (all (\b -> binderReps b == [AstRep "lifted"] || (case binderReps b of [r] -> isWordRep r; _ -> False)) bs)
      (Left "REF multi case binder is outside lifted and word lanes")
    Right (length (filter ((== [AstRep "lifted"]) . binderReps) bs))
  _ -> Left "REF multi case needs one source data alternative"
-- | Incoming references for a primitive-typed case on an application:
-- none declared (the word result rides the word bank unstated, as
-- with void incoming). Primop scrutinees own no resume at all (see
-- 'points'); anything else is not an application and refuses.
primIncoming :: AstAltType -> [AstAlt] -> Either String Int
primIncoming (PrimAlt _) _ = Right 0
primIncoming _ _ = Left "REF case type is outside the bounded family"
validateSourceOn :: AstDoc -> AstRhs -> AstExpr -> Either String ()
validateSourceOn doc rhs body = do
  unless (countTagTerminals body <= 1)
    (Left "REF tagToEnum terminal needs its unique method tail outside the producer scope")
  unless (countTagScruts body <= 1)
    (Left "REF tagToEnum scrutinee needs its unique dispatch outside the producer scope")
  -- See Note [Decline multi-dataToTag in REF case].
  unless (not (multiLargeDataToTag body))
    (Left "REF dataToTagLarge scrutinee needs its unique suspend outside the producer scope")
  walk (argsOf rhs) (maybe [] id (repsOf rhs)) body
  where
    lifted = [AstRep "lifted"]
    -- Per-validation indexes: source bindings, external representation
    -- rows and single-bind-group representations, each built once in
    -- a linear pass; per-operand probes are @O(log N)@
    -- (See Note [B3 Plan Fp Mod Perf]).
    srcMap = Map.fromListWith (flip (++)) [(LM.identityKey k, [(b, r)]) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds, Just k <- [key (binderIdent b)]]
    extRepMap = Map.fromListWith (flip (++)) [(astIdentKey i, [rs]) | AstExternal i _ _ _ (Just rs) _ <- astExternals doc]
    bindRepMap = Map.fromListWith (flip (++)) [(astIdentKey (binderIdent b), [binderReps b]) | AstBindGroup _ [AstBind b _] <- astItems doc]
    -- A dead-end marker never decides representation lookup: a
    -- bottoming external GHC proved never to return (such as
    -- 'GHC.Internal.Err.error') still declares its value
    -- representations, and reads of it replay those declared facts.
    lookupRep scope v = case [binderReps b | b <- scope,binderIdent b == v] of
      [rs] -> Right rs
      _ -> case Map.findWithDefault [] (astIdentKey v) extRepMap of
        [rs] | identOrdinal v == Nothing -> Right rs
        _ -> case Map.findWithDefault [] (astIdentKey v) bindRepMap of
          [rs] -> Right rs
          _ -> Left ("REF case operand lacks a unique in-scope source declaration outside the producer scope: " ++ identName v)
    actual _ (AstVar v) | v == voidPrimIdentity = Right []
    actual scope (AstVar v) = lookupRep scope v
    actual _ (AstLitArg l) = do _ <- staticWordLiteral l; pure [AstRep "int"]
    isData (AstAlt (DataAlt _) _ _) = True
    isData _ = False
    -- | Representation of one repeatable tag operand: a word local in
    -- the allocating scope or a word literal (see Note [Tag-conversion
    -- primop family]). Globals never carry raw words, so scope lookup
    -- (never external or sibling tables) keeps validation and
    -- 'primOperand' emission in exact agreement.
    operandRep scope (AstVar v) | v /= voidPrimIdentity =
      case [binderReps b | b <- scope, binderIdent b == v] of
        [rs] -> Right rs
        _ -> Left "REF tag operand names no unique source local outside the producer scope"
    operandRep _ (AstLitArg l) = do _ <- staticWordLiteral l; pure [AstRep "int"]
    operandRep _ _ = Left "REF tag operand is not a repeatable word value outside the producer scope"
    -- | Inline-shape proofs beyond the scrutinee and alternative walks
    -- (see Note [Non-application scrutinees in the REF case lane]): a
    -- constructor scrutinee must not name its value through a non-void
    -- case binder (the value is never materialized, so the binder
    -- would load garbage), and an empty-array allocation binds exactly
    -- one unlifted component through an unlifted case binder.
    inlineDirectProof scrut binder _ _ = case scrut of
      AstCon {} ->
        unless (binderReps binder == [])
          (Left "REF constructor scrutinee binder is outside the void lane outside the producer scope")
      AstOp (PrimOp op) _ _ _ | isArrayNewOp op ->
        unless (binderReps binder == [AstRep "unlifted"])
          (Left "REF array case binder is outside the unlifted lane outside the producer scope")
      _ -> pure ()
    walk scope expected expr = case expr of
      AstCase scrut b typ alts -> do
        incoming <- case typ of
          AlgAlt _ -> Right lifted
          MultiAlt _ -> case alts of
            [AstAlt (DataAlt _) bs _] -> Right (concatMap binderReps bs)
            _ -> Left "REF multi case needs one source data alternative"
          -- A primitive-typed case scrutinizes one machine word: the
          -- application scrutinee must return exactly the case
          -- representation (see Note [Nested data dispatch with
          -- multi-save resumes]).
          PrimAlt rep -> Right [rep]
          _ -> Left "REF case result representation is outside family"
        unless (case (typ, scrut) of
          (PrimAlt _, _) -> True
          (_, AstApp{}) -> True
          -- A pure tag write scrutinizes inline with no resume (see
          -- Note [Tag-conversion primop family]).
          (AlgAlt _, AstOp (PrimOp op) _ _ _) | isTagToEnumOp op -> True
          -- Known constructors and empty-array allocations evaluate
          -- inline with no resume (see Note [Non-application
          -- scrutinees in the REF case lane]); every @PrimAlt@
          -- scrutinee already admits above, including literals.
          (AlgAlt _, AstCon{}) -> True
          (MultiAlt _, AstCon{}) -> True
          (MultiAlt _, AstOp (PrimOp op) _ _ _) | isArrayNewOp op -> True
          _ -> False)
          (Left "REF case scrutinee is not an application")
        case (typ, scrut) of
          -- An inline tag dispatch covers its tycon exactly (every
          -- constructor exactly once, no DEFAULT), so coverage is total
          -- by construction (see Note [Tag-conversion primop family]).
          (AlgAlt tc, AstOp (PrimOp op) _ _ (Just resultTy)) | isTagToEnumOp op -> do
            unless (tc == resultTy)
              (Left "REF tagToEnum case tycon disagrees with its annotation outside the producer scope")
            unless (binderReps b == lifted)
              (Left "REF tagToEnum case binder is outside the lifted lane outside the producer scope")
            enumCases <- tagEnumCases doc resultTy
            let wantCons = map fst enumCases
                gotCons = [c | AstAlt (DataAlt c) _ _ <- alts]
            unless (all isData alts && length alts == length enumCases
                && length (ordNubIdent gotCons) == length gotCons
                && all (`elem` wantCons) gotCons)
              (Left "REF tagToEnum case does not dispatch its tycon exactly outside the producer scope")
          _ | inlineDirectScrut scrut b typ alts ->
            inlineDirectProof scrut b typ alts
          _ -> pure ()
        walk scope incoming scrut
        mapM_ (branch scope expected b typ) alts
      AstApp fun args -> do
        reps <- mapM (actual scope) args
        unless (all (\r -> r == [] || r == lifted || (case r of [w] -> isWordRep w; _ -> False)) reps)
          (Left "REF case argument representation is outside family")
        case key fun >>= (\k -> case Map.findWithDefault [] (LM.identityKey k) srcMap of [(br)] -> Just br; _ -> Nothing) of
          Just (_,target@AstClosure{}) -> do
            unless (closureUpdate target == "reentrant" && null (closureFree target)
                && length args == length (argsOf target)
                && reps == map binderReps (argsOf target)
                && Just expected == repsOf target)
              (Left "REF case own call disagrees with source formal/result contract")
          _ | null args -> do
                rs <- lookupRep scope fun
                unless (rs == expected && (rs == lifted || (case rs of [w] -> isWordRep w; _ -> False)))
                  (Left "REF local enter does not prove lifted result")
            | key fun /= Nothing -> do
                rs <- lookupRep scope fun
                -- The callee returns exactly what the enclosing case
                -- expects: a lifted value for algebraic cases, the
                -- case word representation for primitive-typed cases
                -- (word-returning applications suspend like algebraic
                -- ones), the tuple lanes for unboxed products.
                unless (rs == expected) (Left "REF external callee is not a lifted source value")
            | otherwise -> Left "REF case local higher-order application is outside family"
      AstCon con args _ -> do
        rs <- mapM (actual scope) args
        case [d | d@(AstConstructor ci _ _ _ _) <- astConstructors doc, ci == con] of
          [d@(AstConstructor _ _ _ arity _)] | unboxedCaseConstructor d -> do
            let flat = concat rs
            unless (all (\r -> r == AstRep "lifted" || isWordRep r) flat
                && length args == fromInteger arity
                && (expected == flat || expected == []))
              (Left "REF unboxed return disagrees with enclosing result contract")
            requireUnboxed con
          [AstConstructor _ _ _ arity (FieldReps fieldReps)] -> do
            unless (expected == lifted && length args == fromInteger arity && concat rs == fieldReps)
              (Left "REF boxed return disagrees with enclosing constructor contract")
          _ -> Left "REF return constructor lacks a unique source declaration"
      AstOp (PrimOp op) args reps ty
        -- A tag read takes exactly one lifted source value and returns
        -- @Int#@ for its @PrimAlt Int#@ case (see Note [Tag-conversion
        -- primop family]).
        | isDataToTagOp op -> do
            unless (length args == 1)
              (Left "REF dataToTag arity disagrees with source outside the producer scope")
            case args of
              [arg] -> do
                rs <- actual scope arg
                unless (rs == lifted)
                  (Left "REF dataToTag operand is outside the lifted lane outside the producer scope")
              _ -> Left "REF dataToTag operand is not a lifted source value outside the producer scope"
            unless (reps == [AstRep "int"] && expected == [AstRep "int"])
              (Left "REF dataToTag result disagrees with the Int# case lane outside the producer scope")
        -- A tag write takes exactly one repeatable word value (a word
        -- local or word literal, never a nested expression) and returns
        -- the lifted enum its annotation declares (see Note
        -- [Tag-conversion primop family]).
        | isTagToEnumOp op -> do
            unless (length args == 1)
              (Left "REF tagToEnum arity disagrees with source outside the producer scope")
            case args of
              [arg] -> do
                rs <- operandRep scope arg
                unless (case rs of [w] -> isWordRep w; _ -> False)
                  (Left "REF tagToEnum operand is outside the word lane outside the producer scope")
              _ -> Left "REF tagToEnum operand is not a repeatable word value outside the producer scope"
            unless (reps == lifted)
              (Left "REF tagToEnum result is outside the lifted lane outside the producer scope")
            unless (expected == lifted)
              (Left "REF tagToEnum use disagrees with the lifted result contract outside the producer scope")
            resultTy <- maybe
              (Left "REF tagToEnum lacks a result tycon annotation outside the producer scope")
              Right ty
            _ <- tagEnumCases doc resultTy
            pure ()
        -- An empty-array allocation takes a static @0@ size, a lifted
        -- element and the erased state token, and returns the unlifted
        -- component its @Solo#@ case binds (see Note [Non-application
        -- scrutinees in the REF case lane]).
        | isArrayNewOp op -> do
            unless (reps == [AstRep "unlifted"] && ty == Nothing)
              (Left "REF array primop result is outside the unlifted Solo lane outside the producer scope")
            unless (expected == [AstRep "unlifted"])
              (Left "REF array primop use disagrees with the unlifted result contract outside the producer scope")
            case args of
              [sizeArg, initArg, stateArg] -> do
                sizeW <- case sizeArg of
                  AstLitArg l -> staticWordLiteral l
                  _ -> Left "REF array size is not a static word literal outside the producer scope"
                unless (sizeW == 0)
                  (Left "REF array allocation size is outside the empty-array fragment outside the producer scope")
                case initArg of
                  AstVar v | v /= voidPrimIdentity -> do
                    rs <- lookupRep scope v
                    unless (rs == lifted)
                      (Left "REF array init is outside the lifted lane outside the producer scope")
                  _ -> Left "REF array init is not a lifted source value outside the producer scope"
                unless (stateArg == AstVar voidPrimIdentity)
                  (Left "REF array state token is not the erased void outside the producer scope")
              _ -> Left "REF array primop arity disagrees with source outside the producer scope"
        | otherwise -> do
            (arity, _, _, _, _, _) <- maybe
              (Left "REF primop is outside the admitted word family")
              Right (lookupPrim op)
            unless (length args == arity)
              (Left "REF primop arity disagrees with source")
            rs <- mapM (actual scope) args
            unless (all (\r -> r == lifted || (case r of [w] -> isWordRep w; _ -> False)) rs)
              (Left "REF primop operand is outside lifted and word lanes")
            unless (case reps of [w] -> isWordRep w; _ -> False)
              (Left "REF primop result is outside the word lane")
      -- A literal scrutinee is already a value (see Note
      -- [Non-application scrutinees in the REF case lane]): the
      -- constant must be a machine word the case representation
      -- carries.
      AstLit l -> do
        _ <- staticWordLiteral l
        case expected of
          [r] | isWordRep r -> pure ()
          _ -> Left "REF literal scrutinee disagrees with the word case lane outside the producer scope"
      _ -> Left "REF case contains unsupported effect/control flow"
    branch scope expected binder typ (AstAlt con bs altBody) = do
      unless (binderRepOk binder && all altBinderRepOk bs)
        (Left "REF case binder representation is outside family")
      case (typ,con) of
        (MultiAlt n,DataAlt c) -> do
          (conName, _) <- maybe (Left "REF multi case is outside the tuple family") Right (unboxedTupleName n)
          unless (length bs == fromInteger n && canonical ConstructorEntity conName c)
            (Left "REF unboxed alternative contract disagrees")
          requireUnboxed c
        (AlgAlt tc,DataAlt c) | canonical TyconEntity "Int" tc -> case
          [(ty,tag,arity,layout) | AstConstructor ci ty tag arity layout <- astConstructors doc,ci==c] of
          [(ty,tag,1,FieldReps [AstRep "int"])] | ty == tc, canonical ConstructorEntity "I#" c
            , length bs == 1, map binderReps bs == [[AstRep "int"]]
            , [tags] <- [ts | AstTycon ti ts <- astTycons doc,ti==tc], tags == [(c,tag)] -> Right ()
          _ -> Left "Int case lacks unique source I# field/tag/tycon proof"
        (AlgAlt tc,DataAlt c) | canonical TyconEntity "List" tc -> case
          [(ty,reps) | AstConstructor ci ty _ _ (FieldReps reps) <- astConstructors doc,ci==c] of
          [(ty,reps)] | ty == tc, reps == map (const (AstRep "lifted")) bs
            , (canonical ConstructorEntity "[]" c && null bs)
              || (canonical ConstructorEntity ":" c && length bs==2) -> Right ()
          _ -> Left "REF List pattern lacks matching source constructor fields"
        (AlgAlt tc,DataAlt c) -> case
          [(ty,tag,arity,layout) | AstConstructor ci ty tag arity layout <- astConstructors doc,ci==c] of
          [(ty,tag,arity,FieldReps fieldReps)] | ty == tc, length bs == fromInteger arity
            , concatMap binderReps bs == fieldReps
            , all (\b -> case binderReps b of [r] -> r == AstRep "lifted" || isWordRep r; _ -> False) bs
            , [tags] <- [ts | AstTycon ti ts <- astTycons doc,ti==tc]
            , lookup c tags == Just tag -> Right ()
          _ -> Left "REF data pattern lacks matching source constructor fields"
        (PrimAlt _,DataAlt _) -> Left "REF primitive case takes no data alternatives"
        (PrimAlt rep,DefaultAlt) | null bs -> do
          unless (binderReps binder == [] || binderReps binder == [rep] && isWordRep rep)
            (Left "REF primitive case binder disagrees with result lane")
          Right ()
        (PrimAlt rep,LitAlt (NumberLiteral _ _)) | null bs -> do
          unless (binderReps binder == [] || binderReps binder == [rep] && isWordRep rep)
            (Left "REF primitive case binder disagrees with result lane")
          Right ()
        (AlgAlt _,DefaultAlt) | null bs -> Right ()
        (MultiAlt _,DefaultAlt) | null bs -> Right ()
        _ -> Left "REF case alternative is outside family"
      walk (bs ++ binder : scope) expected altBody
      where
        binderRepOk b = case (typ, binderReps b) of
          -- A nullary unboxed tuple binds nothing: the void binder
          -- admits vacuously, exactly like the non-tuple void lane.
          -- Anything present must still be lifted or an integral
          -- word; floats, doubles and addresses refuse. Unlifted
          -- components ride the reference lane exactly like lifted ones
          -- (see Note [Non-application scrutinees in the REF case
          -- lane]); the suspend MultiAlt path still refuses them at its
          -- incoming and extraction gates, so only inline shapes admit.
          (MultiAlt _, reps) -> all (\r -> r == AstRep "lifted" || isWordRep r || r == AstRep "unlifted") reps
          (_, []) -> True
          (_, [r]) -> r == AstRep "lifted" || isWordRep r
          _ -> False
        altBinderRepOk b = binderReps b == lifted
          || (isInt typ && binderReps b == [AstRep "int"])
          || binderReps b == [AstRep "unlifted"]
          || (case typ of AlgAlt _ -> True; MultiAlt _ -> True; _ -> False)
             && (case binderReps b of [r] -> r == AstRep "lifted" || isWordRep r; _ -> False)
    requireUnboxed c = case [d | d@(AstConstructor ci _ _ _ _) <- astConstructors doc,ci==c] of
      [d@(AstConstructor _ tc tag _ _)] | unboxedCaseConstructor d
        , [tags] <- [ts | AstTycon ti ts <- astTycons doc,ti==tc]
        , lookup c tags == Just tag -> Right ()
      _ -> Left "REF unboxed product lacks unique source layout/tycon proof"

-- | The wire's labels/counts are placement claims only. Re-derive every
-- result/saved lane and all emitted operations from the complete source.
lowerRefCaseMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerRefCaseMethods doc req alt
  | closedLiteralCafShape doc (rbaIdent alt) = do
      expectedLabel <- sourceLabel doc (rbaIdent alt)
      unless (rbaLabel alt == expectedLabel && rbaInfoIndex alt == fromInteger expectedLabel)
        (Left "literal CAF placement disagrees with source block allocation")
      lowerClosedLiteralCafMethods doc req alt expectedLabel
  | fpFmaCallShape doc (rbaIdent alt) || doubleFmaCallShape doc (rbaIdent alt) = do
      expected <- sourceLabel doc (rbaIdent alt)
      unless (rbaLabel alt==expected && rbaInfoIndex alt==fromInteger expected)
        (Left "FMA caller placement disagrees with source block allocation")
      callee <- if doubleFmaCallShape doc (rbaIdent alt)
        then doubleFmaCallCallee doc (rbaIdent alt)
        else fpFmaCallCallee doc (rbaIdent alt)
      workerLabel <- sourceLabel doc callee
      unless ([mbLabel b | b<-mrBindings req,mbId b==callee]==[Just workerLabel])
        (Left "FMA caller target label disagrees with source worker placement")
      if doubleFmaCallShape doc (rbaIdent alt)
        then lowerDoubleFmaCallMethods doc req alt
        else lowerFpFmaCallMethods doc req alt
  | fpFmaShape doc (rbaIdent alt) = do
      expectedLabel <- sourceLabel doc (rbaIdent alt)
      unless (rbaLabel alt == expectedLabel && rbaInfoIndex alt == fromInteger expectedLabel)
        (Left "FMA placement disagrees with source block allocation")
      unless (case alt of RefBodyAlt{} -> True; _ -> False)
        (Left "FMA source worker requires an ordinary no-resume alternative")
      method <- lowerFpFmaMethod doc req alt
      pure [method]
  | boxedDoubleCaseShape doc (rbaIdent alt) = do
      expectedLabel <- sourceLabel doc (rbaIdent alt)
      unless (rbaLabel alt == expectedLabel && rbaInfoIndex alt == fromInteger expectedLabel)
        (Left "boxed Double CAF placement disagrees with source block allocation")
      unless (case bodyAltResumes alt of [CaseResume{}] -> True; _ -> False)
        (Left "boxed Double CAF requires one ordinary REF-only resume claim")
      lowerBoxedDoubleCaseMethods doc req alt
  | boxedFpCaseShape doc (rbaIdent alt) = do
      expectedLabel <- sourceLabel doc (rbaIdent alt)
      unless (rbaLabel alt == expectedLabel && rbaInfoIndex alt == fromInteger expectedLabel)
        (Left "boxed Float CAF placement disagrees with source block allocation")
      lowerBoxedFpCaseMethods doc req alt
  | Just (_,AstClosure _ _ _ _ AstLet{} _ _) <- source doc (rbaIdent alt) =
      lowerConstructorLetMethod doc req alt
-- The sequencing spine lowers through the same entry\/resume method
-- shape, banks and placement as the established case family; only the
-- scrutinee vocabulary and single-alternative binding differ. Sat
-- actions lower through the cloning Pap capture plus one private
-- FUNCTION entry per action (the descriptor derives at runtime from
-- the action row via 'Pap.descriptor', never as an executable row),
-- and @catch#@ terminals through the compiled handler frame plus one
-- private trampoline and pop-catch each.
lowerRefCaseMethods doc req alt
  | schedSeqShape doc (rbaIdent alt) = lowerSchedSpineMethods doc req alt
lowerRefCaseMethods doc req alt = do
  (_,rhs) <- maybe (Left "REF case binding is not unique") Right (source doc ident)
  unless (caseShape doc ident) (Left "REF case alternative disagrees with source")
  -- Join bodies lower through their beta-reduced inline form (see Note
  -- [Nested data dispatch with multi-save resumes]): layout,
  -- validation, points and slots all read the inlined body. The
  -- global-reference claim stays on the original body the producer
  -- walked: inlining preserves the free set but not its order.
  inlined <- refBodyOf doc ident
  validateSourceOn doc rhs inlined
  ps <- points inlined
  expectedLabel <- sourceLabel doc ident
  let resumes = bodyAltResumes alt
  unless (case (null ps,alt) of (True,RefBodyAlt{}) -> True; (False,RefCaseBodyAlt{}) -> True; _ -> False)
    (Left "case alternative constructor disagrees with source suspension count")
  unless (all (\r -> case r of CaseResume{} -> True; CaseWordResume{} -> crSavedW r == 1 && crSavedR r == 0 && crIncomingR r == 1; CaseWordResultResume{} -> False) resumes)
    (Left "word case resume variant must claim exactly one saved word")
  unless (rbaLabel alt == expectedLabel && rbaInfoIndex alt == fromInteger expectedLabel
      && map crLabel resumes == [expectedLabel+1 .. expectedLabel+toInteger (length ps)])
    (Left "REF case labels disagree with source block allocation")

  -- An entry-only worker must stage at least one value (any
  -- non-void representation): resumption-free constant workers belong
  -- to another lane, while inline value, constructor and allocation
  -- workers bind real locals (see Note [Non-application scrutinees in
  -- the REF case lane]).
  unless (length resumes == length ps && (not (null resumes) || not (null (valueLocalsOn (argsOf rhs) inlined))))
    (Left "REF case resume count disagrees with source")
  layout <- caseResumeLayout doc ident
  unless ([(crIncomingR r,crSavedR r,crSavedW r) | r <- resumes] == layout)
    (Left "REF case resume liveness disagrees with source")
  let formals = argsOf rhs
  spells <- mapM (\b -> case binderReps b of
    [] -> Right "void"
    [r] -> Right (repSpelling r)
    _ -> Left "REF case formal needs exactly one representation") formals
  unless (all formalRepOk formals
      && rbaKind alt == (entryKind rhs) && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == map repSpelling (maybe [] id (repsOf rhs))
      && rbaRefs alt == caseGlobalRefs (bodyOf rhs) && null (rbaCaptures alt))
    (Left "REF case entry metadata disagrees with source")
  unless (length (ordNubIdent (map binderIdent formals ++ locals inlined)) <= 62)
    (Left "REF case local bank exceeds bounded slot count")
  let allIds = ordNubIdent (map binderIdent formals ++ locals inlined)
      slots = scanl (\slot v -> slot + if Set.member (astIdentKey v) wordSet then 2 else 1) 2 allIds
      env = zip allIds slots
      maxLocals = 1 + lastSlotDefault slots
      pointLabels = zip ps resumes
      -- Reserve while incoming banks and the old explicit frame still
      -- own every semantic root. Failure leaves that frame untouched;
      -- success stages locals/frames without another reservation.
      method label info prefix expr = do
        (code, _) <- emitS env pointLabels (0 :: Int) expr
        pure (FinishedMethod ident owner ("b"++show label) descriptor
          (mrDocHash req) (mrSrcHash req) maxLocals [info] (FLabel ("b"++show label) : reservation expr ++ prefix ++ code))
  entryLoads <- concat <$> mapM (\(n,b) -> do
    slot <- local env (binderIdent b)
    pure (bankRef n ++ [FStoreRef slot]))
    (zip [0..] [b | b <- formals, binderReps b == [AstRep "lifted"]])
  -- Word formals arrive in the word bank (the caller stages them per
  -- bank, mirroring 'callCode', and the entry Info claims them): stage
  -- each into its double-width local like the lifted lane above.
  entryWordLoads <- concat <$> mapM (\(n,b) -> do
    slot <- local env (binderIdent b)
    pure (bankWord n ++ [FStoreWord slot]))
    (zip [0..] [b | b <- formals, case binderReps b of [r] -> isWordRep r; _ -> False])
  entry <- method (rbaLabel alt)
    (MethodInfo (rbaInfoIndex alt) (rbaKind alt) ("b"++show (rbaLabel alt)) (length formals) (length [() | b <- formals, case binderReps b of [r] -> isWordRep r; _ -> False])
      (length [() | b <- formals,binderReps b == [AstRep "lifted"]]) 0 0 False)
    (entryLoads ++ entryWordLoads) inlined
  rest <- mapM (resumeMethod env pointLabels) pointLabels
  expectedInfos <- caseMethodInfos doc ident
  unless (concatMap fmInfos (entry:rest) == expectedInfos) (Left "REF case emitted infos disagree with source")
  pure (entry : rest)
  where
    -- Word locals read the join-inlined body: when lowering proceeds,
    -- 'refBodyOf' succeeded, and 'bestEffortBody' replays its exact
    -- value (same pure call, deterministic), so no join-capable body
    -- can observe a stale formal-only word set here.
    wordIds = case source doc (rbaIdent alt) of
      Just (_,rhs) -> wordLocalsOn (argsOf rhs) (bestEffortBody rhs)
      _ -> []
    -- Per-method index bundle and word-lane set: every per-operand
    -- table probe below rides these at @O(log N)@
    -- (See Note [B3 Plan Fp Mod Perf]).
    rcx = refCaseIndexOf doc req
    wordSet = Set.fromList (map astIdentKey wordIds)
    -- Declared representations by identifier across formals and the
    -- whole inlined body (same replay argument as 'wordIds'): the
    -- own-call contract needs exact spellings, not lane categories.
    repEnv = case source doc (rbaIdent alt) of
      Just (_,rhs) -> repEnvOf (argsOf rhs) (bestEffortBody rhs)
      _ -> []
    ident = rbaIdent alt
    owner = "hs/" ++ astUnit doc ++ "/" ++ map (\c -> if c == '.' then '/' else c) (astModule doc)
    descriptor = "(Lghcjvm/rts/Fiber;)I"
    local env v = maybe (Left "REF case local has no source slot") Right (lookup v env)
    resumeMethod env ps point@(Point e _ _, r) = case e of
      AstCase scrut binder typ alts
        | isLegacyResume typ alts -> legacyResume env ps point r binder typ alts
        | otherwise -> generalResume env ps point r binder typ alts scrut
      _ -> Left "REF resume source is not a case"
    -- | Shapes the established lane already lowers byte-exactly: the
    -- single @I#@ case over @Int@, nil\/cons over @List@ (either order),
    -- @DEFAULT@-only, and the void\/singleton unboxed products. Every
    -- other validated shape takes the general lane below, so the
    -- established paths never change their emitted operations.
    isLegacyResume (AlgAlt tc) alts
      | canonical TyconEntity "List" tc = case alts of
          [AstAlt DefaultAlt [] _] -> True
          [AstAlt (DataAlt l) [] _, AstAlt (DataAlt r) [b1,b2] _] -> legacyCons l r b1 b2
          [AstAlt (DataAlt l) [b1,b2] _, AstAlt (DataAlt r) [] _] -> legacyCons l r b1 b2
          _ -> False
      | canonical TyconEntity "Int" tc = case alts of
          [AstAlt (DataAlt c) [b] _] ->
            canonical ConstructorEntity "I#" c && binderReps b == [AstRep "int"]
          _ -> False
      | otherwise = False
      where
        legacyCons l r b1 b2 =
          ((canonical ConstructorEntity "[]" l && canonical ConstructorEntity ":" r)
            || (canonical ConstructorEntity ":" l && canonical ConstructorEntity "[]" r))
          && binderReps b1 == [AstRep "lifted"]
          && binderReps b2 == [AstRep "lifted"]
    isLegacyResume (MultiAlt n) alts = case alts of
      [AstAlt (DataAlt _) bs _] -> (n == 0 && null bs) || (n == 1 && length bs == 1)
      _ -> False
    isLegacyResume _ _ = False
    legacyResume env ps (Point _ saved incoming, _) r binder typ alts = do
        pops <- popValues env saved
        let prefix = [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop] ++ pops
            info = MethodInfo (fromInteger (crLabel r)) ReturnPoint ("b"++show (crLabel r)) incoming 0 incoming (crSavedW r) (crSavedR r) False
        branch <- branches env typ binder alts
        -- Branches may themselves suspend; emit each RHS with the same
        -- source-derived label environment rather than flattening cases.
        (codes, _) <- emitAlts env ps alts branch
        -- A DEFAULT-only algebraic case dispatches nothing: the scrutinee
        -- is already WHNF, but WHNF is not necessarily a Con — GHC leaves
        -- a single-method dictionary as a bare function Pap forced and
        -- bound as-is here (T5913/T7126 superclass selection). A checkcast
        -- would fault on such values. Mirror of Codegen.java alg guard
        -- (@if (!alts.isEmpty())@ over non-DEFAULT alts): only the exact
        -- two-data-alt List lane emits the Con tag dispatch; anything else
        -- (including DEFAULT-only) emits no checkcast.
        dispatch <- case typ of
          AlgAlt _ | length alts == 2 -> listDispatch env alts
          AlgAlt _ -> Right []
          _ -> Right []
        pure (FinishedMethod ident owner ("b"++show (crLabel r)) descriptor
          (mrDocHash req) (mrSrcHash req) (strictMax 2 [s + if Set.member (astIdentKey v) wordSet then 3 else 2 | (v,s)<-env]) [info]
          (FLabel ("b"++show (crLabel r)):branchReservation alts++prefix++dispatch++concat codes))
    -- | Shared pop construction for both lanes: payload pops restore
    -- each saved value to its bounded local and republish it to its
    -- bank, in LIFO order. The window checker pins these exact shapes.
    popValues env saved = concat <$> mapM (\v -> do
      s <- local env v
      pure (if Set.member (astIdentKey v) wordSet then
        [FLoadRef 1,FInvokeVirtual fiber "popW" "()J",FStoreWord s] ++ storeWord 0 [FLoadWord s]
        else [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FStoreRef s] ++ storeRef 0 [FLoadRef s])) (reverse saved)
    -- | General nested-data-dispatch resume (see Note [Nested data
    -- dispatch with multi-save resumes]). The delivered banks are
    -- extracted to locals BEFORE any pop: the pops below republish
    -- the banks with saved values, so a resume that unpacked or
    -- dispatched after popping would observe its own saved values
    -- instead of the delivered result. Extraction sits between the
    -- reserve-failure label and the Info pop, keeping the checker's
    -- Info-pop adjacency intact; dispatch then reads a local.
    generalResume env ps (Point _ saved incoming, _) r binder typ alts scrut = do
      bindSlot <- local env (binderIdent binder)
      let info = MethodInfo (fromInteger (crLabel r)) ReturnPoint ("b"++show (crLabel r)) incoming 0 incoming (crSavedW r) (crSavedR r) False
          tagSlot = 2 + length env
      extraction <- case scrut of
        -- A tag read delivers the evaluated constructor: compute the
        -- 0-based index into the case binder word local (see Note
        -- [Tag-conversion primop family]).
        AstOp (PrimOp op) _ _ _ | isDataToTagOp op -> tagExtract env bindSlot
        _ -> generalExtract env bindSlot tagSlot binder typ alts
      pops <- popValues env saved
      let prefix = [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop] ++ pops
      dispatch <- generalDispatch bindSlot tagSlot typ alts
      branch <- generalBranches env bindSlot typ alts
      (codes, _) <- emitAlts env ps alts branch
      pure (FinishedMethod ident owner ("b"++show (crLabel r)) descriptor
        (mrDocHash req) (mrSrcHash req) (strictMax 2 [s + if Set.member (astIdentKey v) wordSet then 3 else 2 | (v,s)<-env]) [info]
        (FLabel ("b"++show (crLabel r)):branchReservation alts++extraction++prefix++dispatch++concat codes))
    -- | Tag-index extraction for a tag-read resume (see Note
    -- [Tag-conversion primop family]). The delivered constructor is
    -- consumed from the REF bank: the checkcast window matches the
    -- established multi-data dispatch exactly (bank-fed checkcast with
    -- an istore terminal), then the 1-based info tag converts to the
    -- 0-based case index in the binder word local. The scratch int
    -- local is the top method local, provably free of source slots
    -- (the resume maximum exceeds every source end by at least one).
    tagExtract env bindSlot = do
      let scratchSlot = strictMax 2 [s + if Set.member (astIdentKey v) wordSet then 3 else 2 | (v, s) <- env] - 1
      unless (scratchSlot >= 2)
        (Left "REF tag resume scratch is outside the method locals")
      pure (bankRef 0
        ++ [FCheckCast "ghcjvm.rts.Con"
           , FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
           , FGetField "ghcjvm.rts.Info" "tag" "I"
           , FStoreInt scratchSlot]
        ++ [FLoadInt scratchSlot, FI2L, FLdcLong 1, FLSub, FStoreWord bindSlot])
    -- | Read the delivered banks into locals before any pop. Data
    -- cases bind the scrutinee and (for multi-data) its tag; unboxed
    -- products unpack every component; primitive cases stage the word
    -- (effect-only cases observe nothing). Field unpacking for the
    -- selected data alternative happens per-branch after dispatch,
    -- reading the saved constructor local, so banks stay intact.
    generalExtract env bindSlot tagSlot binder typ alts = case typ of
      AlgAlt _ -> do
        let datas = [c | AstAlt (DataAlt c) _ _ <- alts]
        unless (not (null datas)) (Left "REF general case has no data alternative")
        tagPart <- case datas of
          [_] -> Right []
          _ -> Right (bankRef 0
            ++ [FCheckCast "ghcjvm.rts.Con"
               , FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
               , FGetField "ghcjvm.rts.Info" "tag" "I"
               , FStoreInt tagSlot])
        pure (bankRef 0 ++ [FStoreRef bindSlot] ++ tagPart)
      MultiAlt _ -> case alts of
        [AstAlt (DataAlt _) bs _] -> extractComponents bs 0 0
          where
            extractComponents [] _ _ = Right []
            extractComponents (b : rest) nr nw = do
              s <- local env (binderIdent b)
              (first, nr', nw') <- case binderReps b of
                [] -> Right ([], nr, nw)
                [rep]
                  | rep == AstRep "lifted" -> Right (bankRef nr ++ [FStoreRef s], nr + 1, nw)
                  | isWordRep rep -> Right (bankWord nw ++ [FStoreWord s], nr, nw + 1)
                  | otherwise -> Left "REF multi component is outside lifted and word lanes"
                _ -> Left "REF multi component needs exactly one representation"
              (first ++) <$> extractComponents rest nr' nw'
        _ -> Left "REF general multi case needs one source data alternative"
      PrimAlt _ -> case binderReps binder of
        [] -> Right []
        [rep]
          | isWordRep rep -> do
              s <- local env (binderIdent binder)
              pure (bankWord 0 ++ [FStoreWord s])
          | otherwise -> Left "REF primitive case binder disagrees with result lane"
        _ -> Left "REF primitive case binder needs exactly one representation"
      _ -> Left "REF general case type is outside the bounded family"
    -- | Dispatch on a local after the pops. Single proven constructors
    -- and DEFAULT-only cases fall through; multi-data cases chain
    -- tag compares against the extracted tag local; primitive cases
    -- compare the staged word against literal alternatives.
    generalDispatch bindSlot tagSlot typ alts = case typ of
      AlgAlt _ -> do
        let datas = [(n, c) | (n, AstAlt (DataAlt c) _ _) <- zip [0 :: Int ..] alts]
            defs = [n | (n, AstAlt DefaultAlt _ _) <- zip [0 :: Int ..] alts]
        unless (length datas + length defs == length alts)
          (Left "REF general case alternative is outside data dispatch")
        case datas of
          [] -> Right []
          [(n0, c0)] -> case defs of
            [] -> Right []
            [nd] -> do
              t0 <- dataTag c0
              Right [FLoadInt tagSlot, FI2L, FLdcLong t0, FLCmp, FIfEq ("alt" ++ show n0), FGoto ("alt" ++ show nd)]
            _ -> Left "REF general case has too many defaults"
          _ -> do
            defN <- case defs of
              [] -> Right Nothing
              [nd] -> Right (Just nd)
              _ -> Left "REF general case has too many defaults"
            tags <- mapM (dataTag . snd) datas
            fallN <- case defN of
              Just nd -> pure nd
              Nothing -> case lastPairFirst datas of
                Just n -> pure n
                Nothing -> Left "REF general case has no data alternative"
            let cmps = [(n, t) | ((n, _), t) <- zip datas tags, n /= fallN]
            Right (concat
              [[FLoadInt tagSlot, FI2L, FLdcLong t, FLCmp, FIfEq ("alt" ++ show n)] | (n, t) <- cmps]
              ++ [FGoto ("alt" ++ show fallN)])
      MultiAlt _ -> Right []
      PrimAlt _ -> primDispatch bindSlot alts
      _ -> Left "REF general case type is outside the bounded family"
    -- | One proven source tag per data constructor, re-derived from
    -- the constructor table the validator owns.
    dataTag c = case [t | AstConstructor ci _ t _ (FieldReps _) <- astConstructors doc, ci == c] of
      [t] | t >= 0 && t <= 2147483647 -> Right t
      _ -> Left "REF data constructor tag is not uniquely declared"
    -- | Per-alternative setup for the general lane. The scrutinee and
    -- tag are already extracted; data alternatives unpack their fields
    -- from the saved constructor local through the shape-agnostic
    -- field unpackers (no shape-class checkcasts, which the window
    -- checker only admits fed by bank loads).
    generalBranches env bindSlot typ alts = mapM one (zip [0 :: Int ..] alts)
      where
        one (n, AstAlt con bs rhs) = case (typ, con) of
          (AlgAlt _, DataAlt c) -> do
            fieldReps <- dataFields c
            unless (length bs == length fieldReps && concatMap binderReps bs == fieldReps)
              (Left "REF data pattern disagrees with source constructor fields")
            unpack <- unpackFields env bindSlot bs fieldReps
            pure ("alt" ++ show n, unpack, rhs)
          (AlgAlt _, DefaultAlt)
            | null bs -> Right ("alt" ++ show n, [], rhs)
            | otherwise -> Left "REF default alternative carries binders"
          (MultiAlt _, DataAlt _) -> Right ("alt" ++ show n, [], rhs)
          (PrimAlt _, LitAlt _) -> Right ("alt" ++ show n, [], rhs)
          (PrimAlt _, DefaultAlt)
            | null bs -> Right ("alt" ++ show n, [], rhs)
            | otherwise -> Left "REF default alternative carries binders"
          _ -> Left "REF general case alternative is outside data dispatch"
    -- | Field layout re-proven from the constructor table: only
    -- record layouts unpack positionally; unboxed layouts refuse.
    dataFields c = case [reps | AstConstructor ci _ _ _ (FieldReps reps) <- astConstructors doc, ci == c] of
      [reps] -> Right reps
      _ -> Left "REF data pattern lacks a unique source field layout"
    -- | Unpack every field from the saved constructor local: the index
    -- counts same-bank fields in source-declared order, matching the
    -- runtime carrier the backend fills positionally per bank.
    unpackFields env conLocal bs fieldReps = do
      (ops, _, _) <- foldM one ([], 0 :: Int, 0 :: Int) (zip bs fieldReps)
      pure ops
      where
        one (acc, nr, nw) (b, rep) = do
          s <- local env (binderIdent b)
          case rep of
            _ | rep == AstRep "lifted" -> pure
              (acc ++ [FLoadRef conLocal, FLdcInt nr
                      , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "refField" "(Ljava/lang/Object;I)Ljava/lang/Object;"
                      , FStoreRef s], nr + 1, nw)
              | isWordRep rep -> pure
              (acc ++ [FLoadRef conLocal, FLdcInt nw
                      , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "wordField" "(Ljava/lang/Object;I)J"
                      , FStoreWord s], nr, nw + 1)
              | otherwise -> Left "REF data field is outside lifted and word lanes"
    -- | Dispatch a staged word local against literal alternatives with
    -- a default or last-literal fallthrough, mirroring the tag chain.
    primDispatch bindSlot alts = do
      let litNs = [(n, lit) | (n, AstAlt (LitAlt lit) _ _) <- zip [0 :: Int ..] alts]
          defNs = [n | (n, AstAlt DefaultAlt _ _) <- zip [0 :: Int ..] alts]
      unless (length litNs + length defNs == length alts)
        (Left "REF primitive alternative is outside the literal lane")
      vals <- mapM (\(n, lit) -> do v <- litValue lit; Right (n, v)) litNs
      case vals of
        [] -> Right []
        _ -> do
          fallN <- case defNs of
            (d : _) -> pure d
            [] -> case lastPairFirst vals of
              Just n -> pure n
              Nothing -> Left "REF primitive alternative is outside the literal lane"
          let cmps = [(n, v) | (n, v) <- vals, n /= fallN]
          Right (concat
            [[FLoadWord bindSlot, FLdcLong v, FLCmp, FIfEq ("alt" ++ show n)] | (n, v) <- cmps]
            ++ [FGoto ("alt" ++ show fallN)])
    -- | One machine-word literal value, wrapped to the signed 64-bit
    -- carrier exactly like the static word path, so dispatch compares
    -- the same representation the banks deliver.
    litValue (NumberLiteral _ text) = case readMaybe text of
      Just v | v >= negate (2 ^ (63 :: Int)) && v < 2 ^ (64 :: Int) ->
        Right (if v >= 2 ^ (63 :: Int) then v - 2 ^ (64 :: Int) else v)
      _ -> Left "REF primitive literal is outside the machine-word lane"
    litValue _ = Left "REF primitive literal is outside the machine-word lane"
    -- | An unboxed-tuple constructor by layout: the producer table
    -- omits them (they never need a runtime Info), so terminals and
    -- cases agree on the bank contract instead.
    unboxedTupleCon c =
      case [() | d@(AstConstructor ci _ _ _ _) <- astConstructors doc, ci == c, unboxedCaseConstructor d] of
        [_] -> True
        _ -> False
    -- | Module @cons@-table load of one constructor Info, mirroring
    -- the tree lane's descriptor addressing.
    consLoad idx =
      [FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;", FLdcInt idx, FArrayLoad]
    -- | Constructor identity mirroring the producer's table key, so the
    -- terminal loads exactly the row validation proved.
    ctorIdentity c = do
      unless (identEntity c == ConstructorEntity) (Left "REF constructor reference names a non-constructor entity")
      unit <- maybe (Left "REF constructor lacks a source unit") Right (identUnit c)
      modul <- maybe (Left "REF constructor lacks a source module") Right (identModule c)
      pure (LM.Identity "constructor" unit modul (identName c) (identNamespace c) (fmap fromInteger (identOrdinal c)) (identParent c))
    -- | Index of one constructor in the request's source-order table.
    ctorIndex c = do
      ci <- ctorIdentity c
      case [i | (i, row) <- zip [0 :: Int ..] (mrConstructors req), LM.ctorId row == ci] of
        [i] -> Right i
        _ -> Left "REF return constructor lacks a unique source table index"
    -- | Nullary-enum constructor allocation for one @tagToEnum#@
    -- dispatch arm (see Note [Tag-conversion primop family]): the
    -- exact boxed-constructor terminal with empty word and reference
    -- arrays (the tycon proof guarantees nullary layouts), leaving the
    -- fresh value on the stack for the caller to store.
    tagBoxCon idx =
      consLoad idx
        ++ [FNewWordArray 0, FNewRefArray 0]
        ++ [FInvokeStatic "ghcjvm.rts.Con" "make" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Con;"]
        ++ [FLoadRef 1] ++ consLoad idx
        ++ [FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I"
           , FI2L, FLdcLong 8, FLMul
           , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"]
    -- | One primop operand as a stack value: words as longs, lifted
    -- references as objects (pointer equality only). Words must be
    -- locals (statics hold objects, never raw words); references may
    -- be locals or statics, never the erased marker.
    primOperand env wop arg = case arg of
      AstLitArg l
        | wop /= WPtrEq -> do w <- staticWordLiteral l; Right [FLdcLong w]
      AstVar v | v /= voidPrimIdentity -> do
        c <- loadVar env v
        case wop of
          WPtrEq
            | Set.member (astIdentKey v) wordSet -> Left "REF pointer comparison needs lifted operands"
            | otherwise -> Right c
          _
            | Set.member (astIdentKey v) wordSet -> Right c
            | otherwise -> Left "REF primop operand is outside the word lane"
      _ -> Left "REF primop operand is not a local value or literal"
    -- | Narrow one operand to its declared width: mask always (high
    -- bits are garbage for sub-word values), then sign-extend when
    -- signed. Full-width operands pass through untouched.
    narrowOperand w s code
      | w >= 64 = Right code
      | otherwise =
          let mask = (2 ^ w) - 1 :: Integer
          in Right (code ++ [FLdcLong mask, FLAnd]
            ++ if s then [FLdcInt (64 - w), FLShl, FLdcInt (64 - w), FLShr] else [])
    -- | Narrow one result to its declared width, mirroring the operand
    -- treatment so producers and dispatch compare canonical values.
    narrowResult w s code
      | w >= 64 = Right code
      | otherwise =
          let mask = (2 ^ w) - 1 :: Integer
          in Right (code ++ [FLdcLong mask, FLAnd]
            ++ if s then [FLdcInt (64 - w), FLShl, FLdcInt (64 - w), FLShr] else [])
    -- | Evaluate one word primop to a long on the stack, consuming one
    -- fresh-label supply slot per materialized comparison. Arithmetic
    -- maps to the long ALU; signed comparisons use @lcmp@, unsigned
    -- ones the admitted @Long.compareUnsigned@; both materialize
    -- @0@\/@1@ through uniquely supplied labels.
    applyPrimop supply wop ow os rw rs args = do
      (core, supply') <- case wop of
        WPtrEq -> case args of
          [a, b] -> Right (a ++ b
            ++ [FInvokeStatic "java.util.Objects" "equals" "(Ljava/lang/Object;Ljava/lang/Object;)Z", FI2L], supply)
          _ -> Left "REF pointer comparison needs two operands"
        _ -> do
          narrowed <- mapM (narrowOperand ow os) args
          materialize supply wop narrowed
      final <- case wop of
        WEq -> Right core
        WNe -> Right core
        WLt -> Right core
        WLe -> Right core
        WGt -> Right core
        WGe -> Right core
        WULt -> Right core
        WULe -> Right core
        WUGt -> Right core
        WUGe -> Right core
        WPtrEq -> Right core
        _ -> narrowResult rw rs core
      Right (final, supply')
      where
        materialize s op ns = case (op, ns) of
          (WAdd, [a, b]) -> Right (a ++ b ++ [FLAdd], s)
          (WSub, [a, b]) -> Right (a ++ b ++ [FLSub], s)
          (WMul, [a, b]) -> Right (a ++ b ++ [FLMul], s)
          (WAnd, [a, b]) -> Right (a ++ b ++ [FLAnd], s)
          (WOr, [a, b]) -> Right (a ++ b ++ [FLOr], s)
          (WXor, [a, b]) -> Right (a ++ b ++ [FLXor], s)
          (WNot, [a]) -> Right (a ++ [FLdcLong (-1), FLXor], s)
          (WId, [a]) -> Right (a, s)
          (WPtrEq, [a, b]) -> Right (a ++ b
            ++ [FInvokeStatic "java.util.Objects" "equals" "(Ljava/lang/Object;Ljava/lang/Object;)Z", FI2L], s)
          -- Comparisons materialize @0@/@1@ through a join: the
          -- condition jumps to the pushed value it selects, so every
          -- named target owns its label. True-target operators jump to
          -- their @1@ push; false-target operators jump to their @0@
          -- push while the fallthrough keeps @1@.
          (cmp, [a, b]) | cmp `elem` [WEq, WNe, WLt, WLe] ->
            Right (a ++ b ++ [FLCmp] ++ cond cmp ++ [FLdcLong 0, FGoto d, FLabel t, FLdcLong 1, FLabel d], s + 1)
            where
              t = "primT" ++ show s
              d = "primD" ++ show s
              cond WEq = [FIfEq t]
              cond WNe = [FIfNe t]
              cond WLt = [FIfLt t]
              cond WLe = [FIfLt t, FIfEq t]
              cond _ = []
          (cmp, [a, b]) | cmp `elem` [WGt, WGe] ->
            Right (a ++ b ++ [FLCmp] ++ cond cmp ++ [FLdcLong 1, FGoto d, FLabel f, FLdcLong 0, FLabel d], s + 1)
            where
              f = "primF" ++ show s
              d = "primD" ++ show s
              cond WGt = [FIfLt f, FIfEq f]
              cond WGe = [FIfLt f]
              cond _ = []
          (cmp, [a, b]) | cmp `elem` [WULt, WULe] ->
            Right (a ++ b
              ++ [FInvokeStatic "java.lang.Long" "compareUnsigned" "(JJ)I"]
              ++ cond cmp ++ [FLdcLong 0, FGoto d, FLabel t, FLdcLong 1, FLabel d], s + 1)
            where
              t = "primT" ++ show s
              d = "primD" ++ show s
              cond WULt = [FIfLt t]
              cond WULe = [FIfLt t, FIfEq t]
              cond _ = []
          (cmp, [a, b]) | cmp `elem` [WUGt, WUGe] ->
            Right (a ++ b
              ++ [FInvokeStatic "java.lang.Long" "compareUnsigned" "(JJ)I"]
              ++ cond cmp ++ [FLdcLong 1, FGoto d, FLabel f, FLdcLong 0, FLabel d], s + 1)
            where
              f = "primF" ++ show s
              d = "primD" ++ show s
              cond WUGt = [FIfLt f, FIfEq f]
              cond WUGe = [FIfLt f]
              cond _ = []
          _ -> Left "REF primop arity disagrees with source"
    -- | Inline primop scrutiny: evaluate the primop to a machine word,
    -- stage it in the case binder local, then dispatch exactly like a
    -- suspended primitive resume. Effect-only defaults evaluate and
    -- discard.
    emitPrimopCase env ps supply _ binder op args alts = do
      (arity, ow, os, rw, rs, wop) <- maybe
        (Left "REF primop is outside the admitted word family")
        Right (lookupPrim op)
      unless (length args == arity) (Left "REF primop arity disagrees with source")
      argOps <- mapM (primOperand env wop) args
      (result, supply1) <- applyPrimop supply wop ow os rw rs argOps
      case binderReps binder of
        [] -> case alts of
          [AstAlt DefaultAlt [] rhs] -> do
            (c, supply') <- emitS env ps supply1 rhs
            Right (result ++ [FPop2] ++ c, supply')
          _ -> Left "REF effect-only primop case needs its default arm"
        [rep] | isWordRep rep -> do
          s <- local env (binderIdent binder)
          dispatch <- primDispatch s alts
          (codes, supply') <- foldM one ([], supply1) (zip [0 :: Int ..] alts)
          Right (result ++ [FStoreWord s] ++ dispatch ++ concat codes, supply')
        _ -> Left "REF primitive case binder disagrees with result lane"
      where
        -- A single @DEFAULT@ arm needs no label (its dispatch is
        -- empty, so control reaches it by fallthrough); omitting the
        -- dead label keeps a nested single-default case unique.
        one (acc, s) (_, AstAlt DefaultAlt [] rhs) | length alts == 1 = do
          (c, s') <- emitS env ps s rhs
          Right (acc ++ [c], s')
        one (acc, s) (n, AstAlt _ _ rhs) = do
          (c, s') <- emitS env ps s rhs
          Right (acc ++ [FLabel ("alt" ++ show n) : c], s')
    -- | Inline tag-write dispatch: evaluate the repeatable word operand
    -- per alternative (a word local load or word literal, pure like the
    -- inline primop scrutinee), compare against the 0-based tag, and
    -- allocate the matching nullary constructor into the case binder
    -- local before the arm body. Labels use the dedicated @tagAltN@
    -- namespace (never the lane @altN@ protocol): the dispatch can
    -- nest inside an inline primop arm that already owns @altN@, so
    -- sharing it would collide within one method
    -- (see Note [Tag-conversion primop family]).
    emitTagToEnumCase env ps _supply _ binder resultTy tc operand alts = do
      unless (tc == resultTy)
        (Left "REF tagToEnum case tycon disagrees with its annotation")
      enumCases <- tagEnumCases doc resultTy
      let wantCons = map fst enumCases
          gotCons = [c | AstAlt (DataAlt c) _ _ <- alts]
      unless (length alts == length enumCases
          && length (ordNubIdent gotCons) == length gotCons
          && all (`elem` wantCons) gotCons)
        (Left "REF tagToEnum case does not dispatch its tycon exactly")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "REF tagToEnum case binder is outside the lifted lane")
      bindSlot <- local env (binderIdent binder)
      opCode <- primOperand env WId operand
      let tagOf con = case lookup con enumCases of
            Just t -> Right t
            Nothing -> Left "REF tagToEnum alternative names an undisclosed constructor"
          fallN = length alts - 1
      dispatch <- concat <$> mapM (\(n, arm) -> case arm of
          AstAlt (DataAlt c) _ _ -> do
            zi <- tagOf c
            pure (opCode ++ [FLdcLong zi, FLCmp, FIfEq ("tagAlt" ++ show n)])
          _ -> Left "REF tagToEnum dispatch alternative is outside the data family") (zip [0 :: Int ..] alts)
      branch <- mapM (\(n, arm) -> case arm of
          AstAlt (DataAlt c) bs rhs -> do
            unless (null bs)
              (Left "REF tagToEnum alternative carries binders")
            fieldReps <- dataFields c
            unless (null fieldReps)
              (Left "REF tagToEnum alternative is outside the nullary-enum family")
            idx <- ctorIndex c
            pure ("tagAlt" ++ show n, tagBoxCon idx ++ [FStoreRef bindSlot], rhs)
          _ -> Left "REF tagToEnum dispatch alternative is outside the data family") (zip [0 :: Int ..] alts)
      (codes, supply') <- emitAlts env ps alts branch
      pure (dispatch ++ [FGoto ("tagAlt" ++ show fallN)] ++ concat codes, supply')
    -- | Tag-write terminal: compare the repeatable word operand against
    -- each 0-based constructor tag and allocate the match, with a
    -- last-constructor fallthrough (the lane convention for unchecked
    -- dispatch, matching 'primDispatch'). Labels are method-tail fresh
    -- by construction: validation admits at most one tag terminal per
    -- body (see Note [Tag-conversion primop family]).
    emitTagToEnumTerminal env supply resultTy operand = do
      enumCases <- tagEnumCases doc resultTy
      opCode <- primOperand env WId operand
      arms <- mapM (\(n, (con, zi)) -> do
          fieldReps <- dataFields con
          unless (null fieldReps)
            (Left "REF tagToEnum terminal is outside the nullary-enum family")
          idx <- ctorIndex con
          pure (n, idx, zi)) (zip [0 :: Int ..] enumCases)
      let lastN = length arms - 1
          dispatch = concat [opCode ++ [FLdcLong zi, FLCmp, FIfEq ("tagBox" ++ show n)]
                            | (n, _, zi) <- arms, n /= lastN]
                  ++ [FGoto ("tagBox" ++ show lastN)]
      codes <- mapM (\(n, idx, _) ->
          pure (FLabel ("tagBox" ++ show n) : tagBoxCon idx ++ storeRef 0 [] ++ [FLdcInt 2, FIReturn])) arms
      pure (dispatch ++ concat codes, supply)
    -- | Inline literal scrutiny (see Note [Non-application scrutinees
    -- in the REF case lane]): stage the constant into the case binder
    -- word local, then dispatch exactly like an inline primop case. A
    -- void binder with a single @DEFAULT@ arm is effect-only (the
    -- constant needs no slot); anything else void refuses, since
    -- dispatch reads a staged local.
    emitLitCase env ps supply binder lit alts = do
      w <- staticWordLiteral lit
      case binderReps binder of
        [] -> case alts of
          [AstAlt DefaultAlt [] rhs] -> emitS env ps supply rhs
          _ -> Left "REF effect-only literal case needs its default arm"
        [rep] | isWordRep rep -> do
          s <- local env (binderIdent binder)
          dispatch <- primDispatch s alts
          (codes, supply') <- foldM one ([], supply) (zip [0 :: Int ..] alts)
          Right ([FLdcLong w, FStoreWord s] ++ dispatch ++ concat codes, supply')
        _ -> Left "REF primitive case binder disagrees with result lane"
      where
        -- A single @DEFAULT@ arm needs no label (see 'emitAlts').
        one (acc, s) (_, AstAlt DefaultAlt [] rhs) | length alts == 1 = do
          (c, s') <- emitS env ps s rhs
          Right (acc ++ [c], s')
        one (acc, s) (n, AstAlt _ _ rhs) = do
          (c, s') <- emitS env ps s rhs
          Right (acc ++ [FLabel ("alt" ++ show n) : c], s')
    -- | Inline constructor scrutiny (see Note [Non-application
    -- scrutinees in the REF case lane]): the value is already present,
    -- so each alternative binder wires directly to its constructor
    -- argument atom and control continues in the single arm. The case
    -- binder is void (proven): no constructor value is materialized.
    emitConCase env ps _supply scrut binder alts = case (scrut, alts) of
      (AstCon con args _, [AstAlt (DataAlt c) bs rhs]) -> do
        unless (c == con)
          (Left "REF constructor dispatch names a different constructor outside the producer scope")
        unless (binderReps binder == [])
          (Left "REF constructor scrutinee binder is outside the void lane outside the producer scope")
        unless (length bs == length args)
          (Left "REF constructor wiring disagrees with the source arity outside the producer scope")
        setup <- concat <$> mapM (uncurry wireArg) (zip bs args)
        (codes, supply') <- emitAlts env ps alts [("alt0", setup, rhs)]
        Right (concat codes, supply')
      (AstCon {}, [AstAlt DefaultAlt [] rhs]) -> do
        unless (binderReps binder == [])
          (Left "REF constructor scrutinee binder is outside the void lane outside the producer scope")
        (codes, supply') <- emitAlts env ps alts [("alt0", [], rhs)]
        Right (concat codes, supply')
      _ -> Left "REF constructor dispatch is outside the single-arm inline family"
      where
        wireArg b (AstVar v)
          | v == voidPrimIdentity =
              Left "REF constructor wiring meets an erased value outside the producer scope"
          | otherwise = do
              (cat, _, code) <- value env (AstVar v)
              s <- local env (binderIdent b)
              case (cat, binderReps b) of
                ("ref", [r]) | r == AstRep "lifted" || r == AstRep "unlifted" ->
                  Right (code ++ [FStoreRef s])
                ("word", [r]) | isWordRep r ->
                  Right (code ++ [FStoreWord s])
                _ -> Left "REF constructor wiring disagrees with the binder lane outside the producer scope"
        wireArg b (AstLitArg l) = do
          w <- staticWordLiteral l
          s <- local env (binderIdent b)
          case binderReps b of
            [r] | isWordRep r -> Right [FLdcLong w, FStoreWord s]
            _ -> Left "REF constructor wiring disagrees with the binder lane outside the producer scope"
    -- | Inline empty-array allocation (see Note [Non-application
    -- scrutinees in the REF case lane]): allocate a fresh empty
    -- @HsArray@ and bind the unlifted component. The
    -- @FNew@\/@dup@\/@<init>(I)V@ window mirrors the admitted @MVar@
    -- allocation window; the element and state arguments need no code
    -- (both are already values, and an empty array needs no fill).
    emitArrayNewCase env ps _supply scrut binder alts = case (scrut, alts) of
      (AstOp (PrimOp op) _ _ _, [AstAlt (DataAlt _) [b] rhs])
        | isArrayNewOp op
        , binderReps binder == [AstRep "unlifted"]
        , binderReps b == [AstRep "unlifted"] -> do
          s <- local env (binderIdent b)
          (codes, supply') <- emitAlts env ps alts
            [("alt0", [FNew "ghcjvm.rts.HsArray", FDup, FLdcInt 0
              , FInvokeSpecial "ghcjvm.rts.HsArray" "<init>" "(I)V"
              , FStoreRef s], rhs)]
          Right (concat codes, supply')
      _ -> Left "REF array allocation is outside the empty-array inline family"
    branches env typ binder as = mapM one (zip [0::Int ..] as)
      where
        one (n,AstAlt con bs rhs) = do
          bindSlot <- local env (binderIdent binder)
          case typ of
            MultiAlt count -> do
              setup <- case (count,bs) of
                (0,[]) -> Right []
                (1,[b]) | binderIdent b `notElem` free rhs -> Right []
                (1,[b]) -> do s <- local env (binderIdent b); pure (bankRef 0++[FStoreRef s])
                _ -> Left "REF multi case binder count disagrees"
              pure ("alt"++show n,setup,rhs)
            AlgAlt _ -> do
              fields <- case con of
                DefaultAlt | null bs -> Right []
                DataAlt c | canonical ConstructorEntity "I#" c, [b] <- bs -> do
                  s <- local env (binderIdent b)
                  pure (bankRef 0++[FCheckCast "ghcjvm.rts.Con$W1",FGetField "ghcjvm.rts.Con$W1" "w0" "J",FStoreWord s])
                DataAlt c | canonical ConstructorEntity "[]" c, null bs -> Right []
                DataAlt c | canonical ConstructorEntity ":" c, length bs == 2 -> concat <$> mapM
                  (\(field,b) -> do
                    unless (binderReps b == [AstRep "lifted"]) (Left "REF cons field is not lifted")
                    s <- local env (binderIdent b)
                    pure (bankRef 0++[FCheckCast "ghcjvm.rts.Con$R2",FGetField "ghcjvm.rts.Con$R2" field "Ljava/lang/Object;",FStoreRef s]))
                  (zip ["r0","r1"] bs)
                _ -> Left "REF algebraic alternative is outside List/default"
              pure ("alt"++show n,bankRef 0++[FStoreRef bindSlot]++fields,rhs)
            _ -> Left "REF unsupported case alternatives"
    listDispatch env as = do
      tags <- mapM (\(AstAlt con _ _) -> case con of
        DataAlt c -> case [t | AstConstructor ci _ t _ (FieldReps _) <- astConstructors doc, ci == c] of
          [t] | t >= 0 && t <= 2147483647 -> Right t
          _ -> Left "REF List constructor tag is not uniquely declared"
        _ -> Left "REF multiway case needs source data tags") as
      case tags of
        [a,b] | a /= b -> pure (bankRef 0++[FCheckCast "ghcjvm.rts.Con",FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;",
          FGetField "ghcjvm.rts.Info" "tag" "I",FStoreInt (2+length env),FLoadInt (2+length env),FI2L,FLdcLong a,FLCmp,FIfEq "alt0",FGoto "alt1"])
        _ -> Left "REF List case tags are not distinct"
    -- | Supply-threaded emission: suspend-cases lower exactly as
    -- 'emit' below (no fresh labels); inline primop cases consume the
    -- supply for comparison materialization, keeping nested inline
    -- labels unique within the method.
    emitS env ps supply expr = case expr of
      -- A pure tag write scrutinizes inline with no resume (see Note
      -- [Tag-conversion primop family]): dispatch over the tycon and
      -- allocate the matching constructor per arm.
      AstCase (AstOp (PrimOp op) [operand] _ (Just resultTy)) binder (AlgAlt tc) alts
        | isTagToEnumOp op -> emitTagToEnumCase env ps supply expr binder resultTy tc operand alts
      -- A tag write in tail position produces the enum value (see Note
      -- [Tag-conversion primop family]).
      AstOp (PrimOp op) [operand] _ (Just resultTy)
        | isTagToEnumOp op -> emitTagToEnumTerminal env supply resultTy operand
      -- A primop scrutinee evaluates inline with no resume (see Note
      -- [Nested data dispatch with multi-save resumes]): the result is
      -- staged to the case binder local and dispatch reads that local,
      -- so no Info is pushed and no Point exists for this case. A tag
      -- read suspends instead and rides the suspend path below
      -- through its Point (see Note [Tag-conversion primop family]).
      AstCase (AstOp (PrimOp op) args _ _) binder (PrimAlt _) alts
        | not (isDataToTagOp op) ->
            emitPrimopCase env ps supply expr binder op args alts
      -- A literal scrutinee stages its constant inline (see Note
      -- [Non-application scrutinees in the REF case lane]).
      AstCase (AstLit l) binder (PrimAlt _) alts ->
        emitLitCase env ps supply binder l alts
      -- A known constructor scrutinee wires its fields inline (see
      -- Note [Non-application scrutinees in the REF case lane]).
      AstCase scrut@(AstCon _ _ _) binder typ alts
        | inlineDirectScrut scrut binder typ alts ->
            emitConCase env ps supply scrut binder alts
      -- An empty-array allocation evaluates inline (see Note
      -- [Non-application scrutinees in the REF case lane]).
      AstCase scrut@(AstOp (PrimOp op) _ _ _) binder typ@(MultiAlt _) alts
        | isArrayNewOp op, inlineDirectScrut scrut binder typ alts ->
            emitArrayNewCase env ps supply scrut binder alts
      _ -> do
        code <- emit env ps expr
        Right (code, supply)
    -- | Emit every alternative RHS with a threaded fresh-label supply:
    -- suspend-cases consume nothing, inline primop cases consume one
    -- slot per materialized comparison. Arm labels are positional
    -- (@altN@ by source order), so a nested case shares its enclosing
    -- arm's label namespace; the finished-method gate refuses such a
    -- duplicate loudly. A single @DEFAULT@ arm needs no label at all:
    -- its dispatch is empty in every lane (see 'primDispatch',
    -- 'generalDispatch', 'legacyResume'), so control reaches it by
    -- fallthrough and omitting the dead label keeps nested
    -- single-default shapes (the tag family among them) unique.
    emitAlts env ps alts branch = foldM one ([], 0 :: Int) (zip branch alts)
      where
        one (acc, s) ((_, setup, rhs), AstAlt DefaultAlt [] _) | length alts == 1 = do
          (c, s') <- emitS env ps s rhs
          Right (acc ++ [setup ++ c], s')
        one (acc, s) ((name, setup, rhs), _) = do
          (c, s') <- emitS env ps s rhs
          Right (acc ++ [FLabel name : setup ++ c], s')
    emit env ps expr = case expr of
      AstCase scrut _ _ _ -> case [(saved,r) | (Point e saved _,r) <- ps,e == expr] of
        [(saved,r)] -> do
          values <- mapM (\v -> do c <- loadVar env v; pure (v,c)) saved
          call <- callCode env scrut
          pure (concat [ [FLoadRef 1]++v++[FInvokeVirtual fiber (if Set.member (astIdentKey ident_) wordSet then "pushW" else "pushR") (if Set.member (astIdentKey ident_) wordSet then "(J)V" else "(Ljava/lang/Object;)V")] | (ident_,v) <- values]
            ++ [FLoadRef 1]++ownInfo (crLabel r)++[FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]++call)
        _ -> Left "REF case has no unique resume placement"
      AstApp{} -> callCode env expr
      AstCon con args _ | any (\n -> canonical ConstructorEntity n con) ["(##)","MkSolo#"] -> do
        vals <- mapM (value env) args
        unless (length vals <= 1 && all ((=="ref") . (\(t,_,_) -> t)) vals) (Left "REF unboxed result shape disagrees")
        pure (concat [storeRef n c | (n,(_,_,c)) <- zip [0..] vals]++[FLdcInt 2,FIReturn])
      -- Wider unboxed products ride the bank contract (see Note [Nested
      -- data dispatch with multi-save resumes]): lifted components to
      -- the REF bank and word components to the WORD bank in source
      -- order, mirroring the consuming MultiAlt unpacking. Erased void
      -- components deliver nothing.
      AstCon con args _ | unboxedTupleCon con -> do
        vals <- mapM (value env) args
        (ops, _, _) <- foldM one ([], 0 :: Int, 0 :: Int) vals
        pure (ops ++ [FLdcInt 2, FIReturn])
        where
          one (acc, nr, nw) (cat, _, c) = case cat of
            "ref" -> Right (acc ++ storeRef nr c, nr + 1, nw)
            "word" -> Right (acc ++ storeWord nw c, nr, nw + 1)
            "void" -> Right (acc, nr, nw)
            _ -> Left "REF unboxed return carries an unsupported value"
      -- Boxed data-constructor terminals allocate through the real
      -- constructor Info (@Con.make@ plus the established allocation
      -- charge): word fields fill a word array and lifted fields an
      -- object array in source order, matching the positional
      -- unpacking the consuming case performs.
      AstCon con args _ -> do
        idx <- ctorIndex con
        fieldReps <- dataFields con
        vals <- mapM (value env) args
        let wCodes = [c | ("word", _, c) <- vals]
            rCodes = [c | ("ref", _, c) <- vals]
            voids = [() | ("void", _, _) <- vals]
        unless (null voids) (Left "REF boxed return carries an erased value")
        unless (length wCodes == length (filter isWordRep fieldReps)
            && length rCodes == length (filter (== AstRep "lifted") fieldReps)
            && length fieldReps == length args)
          (Left "REF boxed return disagrees with source constructor fields")
        let nw = length wCodes
            nr = length rCodes
        unless (nw <= 64 && nr <= 64) (Left "REF boxed return exceeds bounded capture banks")
        let buildArr new store arr =
              [new] ++ concat [[FDup, FLdcInt i] ++ c ++ [store] | (i, c) <- zip [0 :: Int ..] arr]
        pure (consLoad idx
          ++ buildArr (FNewWordArray nw) FArrayStoreLong wCodes
          ++ buildArr (FNewRefArray nr) FArrayStore rCodes
          ++ [FInvokeStatic "ghcjvm.rts.Con" "make" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)Lghcjvm/rts/Con;"]
          ++ [FLoadRef 1] ++ consLoad idx
          ++ [FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I"
             , FI2L, FLdcLong 8, FLMul
             , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"]
          ++ storeRef 0 [] ++ [FLdcInt 2, FIReturn])
      _ -> Left "REF unsupported result expression"
    callCode env (AstApp fun args)
      | null args, key fun == Nothing = do
          c <- loadVar env fun; pure (storeRef 0 c++[FLdcInt 1,FIReturn])
      | Just target <- key fun, Set.member (LM.identityKey target) (rciBindings rcx) = do
          b <- case [b | b <- mrBindings req,mbId b == target] of [b] -> Right b; _ -> Left "REF local call declaration missing"
          vals <- mapM (value env) args
          -- The contract replays exact representation spellings
          -- (See Note [Nested data dispatch with multi-save resumes]):
          -- the
          -- lane category drives bank staging while the spelling must
          -- agree with the declared target formals.
          unless (mbKind b == LM.KindFunction && mbArity b == Just (toInteger (length args))
              && mbArgReps b == Just [case (t,s) of ("ref",_) -> "lifted"; ("void",_) -> "void"; (_,sp) -> sp | (t,s,_) <- vals])
            (Left "REF own call formal contract disagrees")
          label <- maybe (Left "REF own call label missing") Right (mbLabel b)
          pure (concat [storeWord n c | (n,(_,_,c)) <- zip [0..] (filter ((=="word") . (\(t,_,_) -> t)) vals)]
            ++ concat [storeRef n c | (n,(_,_,c)) <- zip [0..] (filter ((=="ref") . (\(t,_,_) -> t)) vals)]
            ++[FLoadRef 1]++ownInfo label++[FPutField fiber "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn])
      | otherwise = do
          callee <- loadVar env fun
          unless (case args of AstVar first:_ -> key first /= Nothing || first == voidPrimIdentity || Set.member (astIdentKey first) wordSet; _ -> True)
            (Left "REF external Apply first actual is not a rooted static or word")
          vals <- mapM (value env) args
          case vals of
            [] -> pure (storeRef 0 callee++[FLdcInt 1,FIReturn])
            (t,_,c):rest -> do
              let push (typ,_,code) = (if typ == "void" then [] else [FLoadRef 1]++code++
                    [FInvokeVirtual fiber (if typ=="ref" then "pushR" else "pushW") (if typ=="ref" then "(Ljava/lang/Object;)V" else "(J)V")])
                    ++[FLoadRef 1,FInvokeStatic "ghcjvm.rts.ApplyFrame" (case typ of "ref"->"ref";"word"->"word";_->"voidFrame") "()Lghcjvm/rts/Info;",FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
              pure (concatMap push (reverse rest)++[FLoadRef 1]++callee++c++
                [FInvokeStatic "ghcjvm.rts.Apply" (case t of "ref"->"applyRef";"word"->"applyWord";_->"applyVoid")
                  (case t of "ref"->"(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";"word"->"(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I";_->"(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),FIReturn])
    -- A tag read enters its lifted operand exactly like the nullary
    -- application enter above: a thunk runs, a value returns at once,
    -- and the resume computes the tag (see Note [Tag-conversion
    -- primop family]).
    callCode env (AstOp (PrimOp op) [AstVar v] _ _) | isDataToTagOp op, v /= voidPrimIdentity = do
      c <- loadVar env v
      pure (storeRef 0 c ++ [FLdcInt 1, FIReturn])
    callCode _ _ = Left "REF case call is not source application"
    value _ (AstVar v) | v == voidPrimIdentity = Right ("void","void",[])
    value env (AstVar v) = do
      c <- loadVar env v
      if Set.member (astIdentKey v) wordSet
        then case lookup v repEnv of
          Just [r] -> pure ("word", repSpelling r, c)
          _ -> Left "REF word operand lacks a unique source representation"
        else pure ("ref", "lifted", c)
    value _ (AstLitArg l@(NumberLiteral typ _)) = do
      w <- staticWordLiteral l
      pure ("word", typ, [FLdcLong w])
    value _ (AstLitArg _) = Left "REF static argument is not a machine-word literal"
    loadVar env v = case key v of
      Nothing -> do s <- local env v; pure [if Set.member (astIdentKey v) wordSet then FLoadWord s else FLoadRef s]
      Just k -> do
        -- A dead-end marker never decides value identity or static
        -- lifecycle: a bottoming global still declares its lifted
        -- value and lifecycle facts, and loads replay those facts.
        -- All probes ride the prebuilt per-method index at @O(log N)@
        -- (See Note [B3 Plan Fp Mod Perf]).
        unless (case [() | (_, _, Just [AstRep "lifted"], _) <- Map.findWithDefault [] (astIdentKey v) (rciExtRows rcx)] of
            [_] -> True
            _ -> Set.member (LM.identityKey k) (rciBindings rcx))
          (Left "REF value lacks unique lifted source declaration")
        (n, actualKind) <- case Map.lookup (LM.identityKey k) (rciStatics rcx) of
          Nothing -> Left "REF global value has no static slot"
          Just (slot, kind, 1) -> Right (slot, kind)
          Just _ -> Left "REF global static lifecycle disagrees with source"
        expectedKind <- case rciSourceOf rcx k of
          Just (_,AstClosure "updatable" "caf" [] [] _ _ _) -> Right "caf"
          Just (_,AstConRhs{}) -> Right "static"
          Just _ -> Left "REF global source value has no supported static lifecycle"
          Nothing -> case [(arity, lf) | (arity, lf, Just [AstRep "lifted"], _) <- Map.findWithDefault [] (astIdentKey v) (rciExtRows rcx),
              identOrdinal v == Nothing] of
            [(0,"thunk")] -> Right "caf"
            [(0,"constructor")] -> Right "static"
            [_] -> Right "closure"
            _ -> Left "REF global static lacks unique lifted external proof"
        unless (actualKind == expectedKind)
          (Left "REF global static lifecycle disagrees with source")
        pure [FLoadRef 0,FGetField owner "statics" "[Ljava/lang/Object;",FLdcInt n,FArrayLoad]
    reservation expr = let (w,r) = budget expr in if w+r == 0 then [] else reserveWR "reserve" w r "case_reserved"
    -- Branches share a bounded capacity reservation before any old-frame
    -- pop. The current-segment helper cannot spill a segment above that
    -- frame on success. Unused branch capacity publishes no stack state.
    -- This budget covers source-owned frames only: Apply may reserve its
    -- own callee frame later, with ordinary RAISE propagation after our
    -- continuation and all its saved roots are complete.
    branchReservation as =
      let budgets = [budget rhs | AstAlt _ _ rhs <- as]
          w = strictMax 0 (map fst budgets)
          r = strictMax 0 (map snd budgets)
      in if w+r == 0 then [] else reserveWR "reserveCurrentSegment" w r "case_reserved"
    budget expr = case expr of
      AstCase scrut _ _ _ ->
        let saved = case points expr of Right (Point _ ss _:_) -> ss; _ -> []
            (w,r) = callBudget scrut
        in (w+length [v | v <- saved, Set.member (astIdentKey v) wordSet],r+length [v | v <- saved, Set.notMember (astIdentKey v) wordSet]+1)
      AstApp{} -> callBudget expr
      _ -> (0,0)
    callBudget (AstApp fun args)
      | Just k <- key fun, Set.member (LM.identityKey k) (rciBindings rcx) = (0,0)
      | otherwise = (length [() | arg <- drop 1 args, case arg of AstLitArg _ -> True; AstVar v -> Set.member (astIdentKey v) wordSet],
          length (drop 1 args) + length [() | AstVar v <- drop 1 args, v /= voidPrimIdentity, Set.notMember (astIdentKey v) wordSet])
    callBudget _ = (0,0)
    ownInfo label = [FLoadRef 0,FGetField owner "infos" "[Lghcjvm/rts/Info;",FLdcInt (fromInteger label),FArrayLoad]

-- | Sequencing-spine method emission. Entry plus one resume per flat
-- site (top sites plus sat sub-spine sites in layout order), plus one
-- private FUNCTION entry per sat action and one trampoline plus one
-- pop-catch per @catch#@ terminal. The sat Pap descriptor is NOT an
-- executable MethodInfo: the heap 'Pap.descriptor' builds it from the
-- action row's name, so only the action FUNCTION row is registered.
schedBinders :: SchedSite -> [AstIdent]
schedBinders site =
  case schedCase site of
    AstCase _ b _ [AstAlt _ bs _] -> binderIdent b : map binderIdent bs
    AstLet _ [AstBind b _] _ -> binderIdent b : concatMap schedBinders (schedSubSites site)
    _ -> concatMap schedBinders (schedSubSites site)

schedSubSites :: SchedSite -> [SchedSite]
schedSubSites site = case schedScrut site of
  ScrutLetSat _ sub _ -> sub
  _ -> []

-- | Flat resume order: each top site followed by its sat sub-spine
-- sites, matching 'schedSeqLayout' (parent triple then sub triples).
flatSpineSites :: [SchedSite] -> [SchedSite]
flatSpineSites = concatMap (\site -> site : concatMap flatOne (schedSubSites site))
  where flatOne sub = sub : concatMap flatOne (schedSubSites sub)

-- | All binders across a site tree: case binders, alternative binders
-- and sat-let binders, recursively.
schedTreeBinders :: [SchedSite] -> [AstIdent]
schedTreeBinders = ordNubIdent . concatMap one
  where
    one site = schedBinders site ++ schedTreeBinders (schedSubSites site)

-- | Deterministic private rows: depth-first over the top sites; at
-- each sat site emit its action FUNCTION row, then recurse into its
-- sub-sites, then emit the trampoline plus pop-catch rows when its
-- sub-tail is a @catch#@ terminal; finally the top tail's own
-- @catch#@ rows (the top spine never carries one, but the traversal
-- stays total). Labels are base+1+flatLen+k. The Pap descriptor row
-- is deliberately absent: 'Pap.descriptor' derives it from the
-- action row name, never from an executable info.
schedPrivateRows :: AstDoc -> LM.Identity -> Integer -> Int -> Either String ([SatCapture], [SchedTail], [MethodInfo])
schedPrivateRows doc ident base flatLen = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  (sites, tailV) <- walkSites doc 0 (map binderIdent (argsOf rhs)) (argsOf rhs) (bodyOf rhs)
  let formals = argsOf rhs
      scope = formals ++ [b | b <- concatMap siteScopeBinder sites]
      siteScopeBinder site = case schedCase site of
        AstCase _ b _ [AstAlt _ bs _] -> b : bs
        AstLet _ [AstBind b _] _ -> [b]
        _ -> []
  caps <- mapM (satPlan scope) (collectSats sites)
  let tails = collectCatches sites tailV
      infos = zipWith infoFor [base + 1 + toInteger flatLen ..] (privSpecs caps tails)
  pure (caps, tails, infos)
  where
    collectSats = concatMap (\site -> case schedScrut site of
      ScrutLetSat sat sub _ -> sat : collectSats sub
      _ -> [])
    collectCatches sites topTail =
      concatMap (\site -> case schedScrut site of
        ScrutLetSat _ sub subTail -> collectCatches sub subTail
        _ -> []) sites
      ++ case topTail of TailCatch{} -> [topTail]; _ -> []
    satPlan scope sat = satCapturePlan scope sat
    privSpecs caps tails =
      [Left cap | cap <- caps] ++ [Right (tailValue, role) | tailValue <- tails, role <- [0 :: Int, 1]]
    infoFor label (Left cap) =
      let (name, arity, nw, nr) = satPrivateInfo cap
      in MethodInfo (fromInteger label) Function name arity nw nr 0 0 False
    -- Role 0 is the trampoline FUNCTION row (formal 2 over incoming
    -- 0W2R, saved 0W0R); role 1 is the pop-catch RETURN_POINT row.
    -- The pop incoming is the protected io-action result lanes: this
    -- family always closes a lifted sat body, so exactly one REF.
    infoFor label (Right (_, 0)) =
      MethodInfo (fromInteger label) Function "<catch-handler>" 2 0 2 0 0 False
    infoFor label (Right _) =
      MethodInfo (fromInteger label) ReturnPoint ("b"++show label) 1 0 1 0 0 False

lowerSchedSpineMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerSchedSpineMethods doc req alt = do
  (_, rhs) <- maybe (Left "scheduling spine source binding missing") Right (source doc ident)
  (sites, tailV) <- walkSites doc 0 (map binderIdent (argsOf rhs)) (argsOf rhs) (bodyOf rhs)
  base <- sourceLabel doc ident
  -- Liveness per site: the binders live after each site are the free
  -- variables of its whole continuation (later sites plus tail). Only
  -- live result lanes are bound; dead lanes are dropped, so the resume
  -- never reads a slot it did not just preserve.
  let flat = flatSpineSites sites
      -- Live-after sets in one reverse pass (see 'caseSpineScopes'):
      -- each site reuses its successor suffix instead of rescanning
      -- it, giving @O(f * l)@ instead of @O(f^2)@ rescans plus a 'nub'
      -- per site, with the exact old suffix-concat order.
      tailFreesHere = schedTailFrees tailV
        ++ concat [schedTailFrees st | st <- allSubTails sites]
      sufFrees = drop 1
        (scanr (\site acc -> ordNubIdent (schedSiteFrees site ++ acc)) [] flat)
      liveAfters = [ordNubIdent (suf ++ tailFreesHere) | suf <- sufFrees]
      allSubTails = concatMap collectSubTails
      collectSubTails site = case schedScrut site of
        ScrutLetSat _ sub subTail -> subTail : concatMap collectSubTails sub
        _ -> concatMap collectSubTails (schedSubSites site)
      spines = concatMap (\site -> case schedScrut site of
        ScrutLetSat sat sub subTail -> (sat, sub, subTail) : concatMap inSub sub
        _ -> [])
        sites
      inSub sub = case schedScrut sub of
        ScrutLetSat sat sub2 subTail2 -> (sat, sub2, subTail2) : concatMap inSub sub2
        _ -> concatMap inSub (schedSubSites sub)
      -- Flat positions with chain origin: top sites continue along
      -- the top chain, sub-sites along their own sat sub-spine.
      -- A sat site's own resume continues the top chain (the sub
      -- spine runs later through the forked Pap), never into its
      -- sub-sites.
      flatPos = concatMap (\site -> (site, Nothing) : subPosOf site) sites
      subPosOf site = case schedScrut site of
        ScrutLetSat sat sub _ -> concatMap (\s -> (s, Just sat) : subPosOf s) sub
        _ -> []
      flatLabels = [base + 1 .. base + toInteger (length flat)]
      nextCont j = case indexMaybe flatPos j of
        Nothing -> Left "scheduling spine position is out of range"
        Just (_, Nothing) -> case [(s, l) | (k, ((s, Nothing), l)) <- zip [0 :: Int ..] (zip flatPos flatLabels), k > j] of
          ((s, l) : _) -> Right (Left (s, l))
          [] -> Right (Right tailV)
        Just (_, Just sat) -> case [(s, l) | (k, ((s, Just sat'), l)) <- zip [0 :: Int ..] (zip flatPos flatLabels), k > j, sat' == sat] of
          ((s, l) : _) -> Right (Left (s, l))
          [] -> case [st | (s, _, st) <- spines, s == sat] of
            [st] -> Right (Right st)
            [] -> Left "scheduling sat sub-spine names no planned terminal"
            _ -> Left "scheduling sat sub-spine terminal is ambiguous"
  let resumes = bodyAltResumes alt
      formals = argsOf rhs
      spells = [case binderReps b of [] -> "void"; _ -> "lifted" | b <- formals]
      allIds = ordNubIdent (map binderIdent formals ++ schedTreeBinders sites)
      schedEnv = zip allIds [2..]
      baseMax = 2 + length allIds
  (caps, catchTails, privInfos) <- schedPrivateRows doc ident base (length flat)
  let needExtra = not (null caps) || not (null catchTails)
      -- Bounded REF scratch for the @putMVar#@ unit closure: the exact
      -- transfer window loads the value from one scratch local, so any
      -- spine suspending on @putMVar#@ reserves the same bounded frame
      -- headroom as sat/catch spines. Reserve-first is structural: every
      -- reserve precedes the scratch store at each call site.
      isPutSite s = case schedScrut s of ScrutPrimop "putMVar#" _ _ -> True; _ -> False
      hasPut = any isPutSite flat
      schedMaxLocals = if needExtra || hasPut then baseMax + 6 else baseMax
      wordsSlot = baseMax
      refsSlot = baseMax + 1
      tagsSlot = baseMax + 2
      handlerSlot = baseMax + 3
  unless (case alt of RefCaseBodyAlt{} -> True; _ -> False)
    (Left "scheduling spine alternative disagrees with source suspension count")
  unless (all (\r -> case r of CaseResume{} -> True; _ -> False) resumes)
    (Left "scheduling spine resume variant must be a plain case resume")
  unless (rbaLabel alt == base && rbaInfoIndex alt == fromInteger base
      && map crLabel resumes == [base+1 .. base+toInteger (length flat)])
    (Left "scheduling spine labels disagree with source block allocation")
  unless (length resumes == length flat && not (null flat))
    (Left "scheduling spine resume count disagrees with source")
  layout <- schedSeqLayout doc ident
  unless ([(crIncomingR r,crSavedR r,crSavedW r) | r <- resumes] == layout)
    (Left "scheduling spine resume liveness disagrees with source")
  unless (all (\b -> binderReps b `elem` [[],[AstRep "lifted"]]) formals
      && rbaKind alt == entryKind rhs && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == map repSpelling (maybe [] id (repsOf rhs))
      && rbaRefs alt == caseGlobalRefs (bodyOf rhs) && null (rbaCaptures alt))
    (Left "scheduling spine entry metadata disagrees with source")
  unless (length allIds + 6 <= 62)
    (Left "scheduling spine local bank exceeds bounded slot count")
  entryLoads <- concat <$> mapM (\(n,b) -> do
    slot <- schedLocal schedEnv (binderIdent b)
    pure (bankRef n ++ [FStoreRef slot]))
    (zip [0..] [b | b <- formals, binderReps b == [AstRep "lifted"]])
  firstSite <- case sites of
    s : _ -> pure s
    [] -> Left "scheduling spine resume count disagrees with source"
  entry <- schedMethodFull schedEnv schedMaxLocals spines (rbaLabel alt)
    (MethodInfo (rbaInfoIndex alt) (rbaKind alt) ("b"++show (rbaLabel alt)) (length formals)
      0 (length [() | b <- formals,binderReps b == [AstRep "lifted"]]) 0 0 False)
    entryLoads firstSite wordsSlot refsSlot tagsSlot handlerSlot caps privInfos base (length flat)
  nexts <- mapM nextCont [0 .. length flat - 1]
  rest <- mapM (\((site, live, r), next) -> schedResume schedEnv schedMaxLocals site live r next wordsSlot refsSlot tagsSlot handlerSlot caps catchTails privInfos (fromInteger base) (toInteger (length flat)))
    (zip (zip3 flat liveAfters resumes) nexts)
  privMethods <- schedPrivateMethods doc schedEnv schedMaxLocals spines wordsSlot refsSlot tagsSlot handlerSlot caps catchTails privInfos flat (fromInteger base)
  expectedInfos <- caseMethodInfos doc ident
  unless (concatMap fmInfos (entry:rest ++ privMethods) == expectedInfos) (Left "scheduling spine emitted infos disagree with source")
  pure (entry : rest ++ privMethods)
  where
    ident = rbaIdent alt
    owner = "hs/" ++ astUnit doc ++ "/" ++ map (\c -> if c == '.' then '/' else c) (astModule doc)
    descriptor = "(Lghcjvm/rts/Fiber;)I"
    schedLocal env v = maybe (Left "scheduling spine local has no source slot") Right (lookup v env)
    -- Bank live-extent: every still-live value is pushed to the
    -- explicit stack (or stays in a source local) before the
    -- transfer, so the stale incoming bank is cleared here, ahead
    -- of the admitted resume-install/call window (which stays
    -- byte-exact: the install reads the module infos table and the
    -- staging reads locals, never the bank).
    clearBank = [FLoadRef 1, FInvokeVirtual fiber "clearResultBank" "()V"]
    -- One method: reserve, push the live set, install the resume info,
    -- run the scrutinee transfer. Pure scrutinee results publish
    -- through @f.r[0]@ so the resume binds uniformly.
    schedMethodFull env maxLocals _spines label info prefix site wSlot rsSlot tSlot hSlot caps privInfos base flatLen = do
      let saved = schedSaved site
      pushes <- concat <$> mapM (\v -> do
        c <- schedLoad env v
        pure ([FLoadRef 1] ++ c ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"])) saved
      let nextLabel = label + 1
      ops <- schedScrutineeFull env maxLocals site wSlot rsSlot tSlot hSlot caps privInfos base flatLen
      let (cw, cr) = schedCallBudget site
      pure (FinishedMethod ident owner ("b"++show label) descriptor
        (mrDocHash req) (mrSrcHash req) maxLocals [info]
        (FLabel ("b"++show label) : reserveWR "reserve" cw (length saved + 1 + cr) "case_reserved" ++ prefix ++ pushes
          ++ clearBank
          ++ [FLoadRef 1] ++ schedInfo nextLabel ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"] ++ ops))
    -- One resume: bind the case and alternative result from @f.r[0]@
    -- (then alias the entered local), discard the return info, restore
    -- the saved set, then emit the continuation.
    schedResume env maxLocals site live r next wSlot rsSlot tSlot hSlot caps tails privInfos base flatLen = do
      -- Root protocol (Dispatcher/Apply/Fiber): the resume is entered
      -- with the delivered result in f.r[0] and the resume info on top
      -- of the explicit stack. The result is therefore bound FIRST,
      -- from r[0] into its slots, before any pop can disturb the bank;
      -- saved refs are then popped WITHOUT republishing over r[0], so
      -- a multi-save resume never overwrites its incoming result. Slot
      -- writes are safe here: no allocation, call or safe point runs
      -- with live refs only in locals; every value live across the
      -- next suspension is pushed to the explicit stack below.
      let discard = [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop]
          -- Resume descriptor mirrors the established REF resume
          -- contract: the incoming lane count, then the validated
          -- alt's own saved word/ref counts.
          info = MethodInfo (fromInteger (crLabel r)) ReturnPoint ("b"++show (crLabel r))
            (schedIncomingR site) 0 (schedIncomingR site) (crSavedW r) (crSavedR r) False
      resultBinds <- schedBindResult env live site
      pops <- concat <$> mapM (\v -> do
        s <- schedLocal env v
        pure [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FStoreRef s]) (reverse (schedSaved site))
      enterAlias <- schedBindEnter env live site
      -- The continuation links by the precomputed flat label: the
      -- next site in this site's own chain (top or sat sub-spine),
      -- or this chain's own terminal. A sat site never continues
      -- into its sub-sites; the sub-spine runs through the forked Pap.
      (topReserve, cont) <- case next of
        Left (nextSite, nextLabel) -> do
          let saved = schedSaved nextSite
          pushes <- concat <$> mapM (\v -> do
            c <- schedLoad env v
            pure ([FLoadRef 1] ++ c ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"])) saved
          ops <- schedScrutineeFull env maxLocals nextSite wSlot rsSlot tSlot hSlot caps privInfos base flatLen
          let (cw, cr) = schedCallBudget nextSite
          pure (reserveWR "reserveCurrentSegment" cw (length saved + 1 + cr) "case_reserved", pushes
            ++ clearBank
            ++ [FLoadRef 1] ++ schedInfo nextLabel ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"] ++ ops)
        Right tailToUse -> do
          ops <- schedTailOpsFull env tailToUse wSlot rsSlot tSlot hSlot caps tails privInfos base flatLen
          -- The @catch#@ tail already carries its single 0,1 frame
          -- reserve after the compiled-frame install and before the
          -- pop-label push; a resume-top reserve here would be a
          -- second reserve in one method and trip the collection
          -- exactly-one-reserve gate. Every other tail relies on the
          -- resume-top reserve, so only the catch tail suppresses it.
          case tailToUse of
            TailCatch _ _ -> pure ([], ops)
            _ -> pure (reserveWR "reserveCurrentSegment" 0 (tailReserve tailToUse) "case_reserved", ops)
      pure (FinishedMethod ident owner ("b"++show (crLabel r)) descriptor
        (mrDocHash req) (mrSrcHash req) maxLocals [info]
        (FLabel ("b"++show (crLabel r)) : topReserve ++ resultBinds ++ enterAlias ++ discard ++ pops ++ cont))
    tailReserve (TailCall fun args) = snd (callBudgetOf fun args)
    tailReserve _ = 0
    -- Result preservation: every non-VOID case and alternative
    -- binder reads the incoming @f.r[0]@ value delivered by the call.
    -- This runs before any saved pop, so no pop can disturb the bank.
    -- The MVar field projects the ENTERED return value (WHNF by the
    -- entry-side transfer), never the original lifted local, which
    -- may have been an unevaluated thunk.
    schedBindResult env live site = case (schedScrut site, schedCase site) of
      (ScrutLetSat sat _ _, _) ->
        let binder = schedSatBinder sat
        in if binder `elem` live then do
          s <- schedLocal env binder
          pure (bankRef 0 ++ [FStoreRef s])
        else pure []
      (ScrutMVarEnter _, AstCase _ _ _ [AstAlt _ [field] _])
        | binderIdent field `elem` live -> do
            fs <- schedLocal env (binderIdent field)
            pure (mvarProjectOps fs)
        | otherwise -> pure []
      (_, AstCase _ b _ [AstAlt _ bs _]) -> concat <$> mapM (\x -> do
        s <- schedLocal env (binderIdent x)
        pure (bankRef 0 ++ [FStoreRef s])) [x | x <- b : bs, binderReps x /= [], binderIdent x `elem` live]
      _ -> Left "scheduling spine resume source is not a single-alternative case"
    -- The MVar enter case binder aliases the ENTERED return value in
    -- @f.r[0]@ (bound from the bank before the pops), never the
    -- original lifted local. The slot read is safe: no allocation,
    -- call or safe point runs between the binds and this store, and
    -- the value stays explicit in its local. Dead aliases are dropped.
    schedBindEnter env live site = case (schedScrut site, schedCase site) of
      (ScrutMVarEnter _, AstCase _ b _ _)
        | binderReps b /= [], binderIdent b `elem` live -> do
            cb <- schedLocal env (binderIdent b)
            pure (bankRef 0 ++ [FStoreRef cb])
        | otherwise -> pure []
      _ -> pure []
    -- Spine tail: a full external\/sibling call stages Apply frames and
    -- returns the status; the void unboxed return publishes through the
    -- bank; @catch#@ installs the compiled handler frame and enters
    -- the io closure through the exception family.
    schedTailOpsFull env t _wSlot _rsSlot _tSlot hSlot caps tails _privInfos base flatLen = case t of
      TailCall fun args -> schedApply env fun args
      TailCon -> do
        uc <- schedLoad env unitTupleCon
        pure (storeRef 0 uc ++ [FLdcInt 2, FIReturn])
      TailCatch action handler -> do
        actSlot <- schedLocal env action
        hc <- schedLoad env handler
        (trampLabel, popLabel) <- catchLabels action
        let okLabel = "catch_ok_" ++ show popLabel
            prefix = catchTrampolinePrefix owner (fromInteger trampLabel)
            push = CatchPush (fromInteger trampLabel) hSlot okLabel
            pushSection = catchPushOps prefix push
        case checkCatchPush pushSection push of
          Left why -> Left ("scheduling catch# push disagrees with source: " ++ why)
          Right () -> pure ()
        let enterSection = catchEnterOps [FLoadRef actSlot]
        case checkCatchEnter enterSection of
          Left why -> Left ("scheduling catch# enter disagrees with source: " ++ why)
          Right () -> pure ()
        pure (hc ++ [FStoreRef hSlot]
          ++ [FLoadRef 1] ++ prefix
          ++ drop (1 + length prefix) pushSection
          ++ reserveWR "reserve" 0 1 "catch_reserved"
          ++ [FLoadRef 1] ++ schedInfo popLabel ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
          ++ enterSection)
      where
        ncaps = length caps
        catchLabels action =
          case [i | (i, st) <- zip [0 :: Int ..] tails, tailAction st == Just action] of
            [i] -> Right (base + 1 + flatLen + toInteger ncaps + 2 * toInteger i,
                          base + 1 + flatLen + toInteger ncaps + 2 * toInteger i + 1)
            [] -> Left "scheduling catch# terminal names no planned catch of this spine"
            _ -> Left "scheduling catch# terminal action is ambiguous in this spine"
        tailAction (TailCatch action _) = Just action
        tailAction _ = Nothing
    -- Scrutinee transfers. External and tail calls stage Apply frames
    -- over source-proven lifted values; primops use the runtime
    -- builders; sat uses the cloning Pap capture and fork the runtime
    -- spawner, both over source-proven locals. The @putMVar#@ unit
    -- closure stages into one bounded REF scratch local before the
    -- exact transfer window, so the multi-op static load never lands
    -- inside the admitted resume-install/bank-stage/invoke window; the
    -- window itself stays the exact 'mvarPutOps' shape over the scratch
    -- load. Reserve already precedes this staging at every call site.
    schedScrutinee env maxLocals site = case (schedScrut site, schedCase site) of
      (ScrutExtCall fun args, _) -> schedApply env fun args
      (ScrutMVarEnter v, AstCase _ _ _ [AstAlt _ [_] _]) -> do
        vc <- schedLoad env v
        pure (mvarEnterOps vc)
      (ScrutPrimop "newMVar#" _ _, AstCase _ _ _ [AstAlt _ [field] _]) -> do
        fs <- schedLocal env (binderIdent field)
        pure (mvarAllocOps fs)
      (ScrutPrimop "takeMVar#" [AstVar mvar, _] _, _) -> do
        mc <- schedLoad env mvar
        pure (mvarTakeOps mc)
      (ScrutPrimop "putMVar#" [AstVar mvar, AstVar unit, _] _, _) -> do
        mc <- schedLoad env mvar
        uc <- schedLoad env unit
        let scratch = maxLocals - 2
        unless (scratch >= 2 && scratch + 1 <= maxLocals)
          (Left "scheduling putMVar# scratch local exceeds the bounded maxLocals cap")
        pure (uc ++ [FStoreRef scratch] ++ mvarPutOps mc [FLoadRef scratch])
      (ScrutPrimop "fork#" _ _, _) -> schedForkOps env site
      (ScrutPrimop name _ _, _) -> Left ("scheduling primop is outside the admitted set: " ++ name)
      (ScrutLetSat{}, _) -> Left "scheduling spine scrutinee needs the capture slices (use schedScrutineeFull)"
      _ -> Left "scheduling spine scrutinee disagrees with source"
    schedForkOps env site = case (schedScrut site, schedCase site) of
      (ScrutPrimop "fork#" [AstVar action, AstVar tok] _, AstCase _ _ _ [AstAlt _ [field] _]) -> do
        unless (tok == schedVoidToken) (Left "scheduling fork# takes one action closure and the void token")
        ac <- schedLoad env action
        fs <- schedLocal env (binderIdent field)
        pure (forkOps ac fs)
      _ -> Left "scheduling fork# takes one action closure and the void token"
    schedVoidToken = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
    schedScrutineeFull env maxLocals site wSlot rsSlot tSlot _hSlot caps privInfos _base _flatLen =
      case schedScrut site of
        ScrutLetSat sat _ _ -> schedSatOps env maxLocals sat wSlot rsSlot tSlot caps privInfos
        ScrutPrimop "fork#" _ _ -> schedForkOps env site
        _ -> schedScrutinee env maxLocals site
    -- Sat capture: build the cloning Pap over the canonical free
    -- environment, publish the action in @f.r[0]@ and return. The
    -- descriptor is derived at runtime from the owned action
    -- FUNCTION info name via 'Pap.descriptor' (heap object only, no
    -- executable PAP info row); the action row keeps source formal
    -- arity one with the physical free-env lanes.
    schedSatOps env maxLocals sat wSlot rsSlot tSlot caps privInfos = do
      cap <- case [c | c <- caps, satAction c == schedSatBinder sat] of
        [c] -> Right c
        [] -> Left "scheduling sat site names no planned capture of this spine"
        _ -> Left "scheduling sat site action is ambiguous in this spine"
      actSlot <- schedLocal env (schedSatBinder sat)
      -- The action label is paired by full source identity, never by
      -- display name: sibling sats share the binder display name with
      -- distinct full ordinals, so a name match is ambiguous by
      -- construction. The pairing follows the private-row traversal
      -- order (one leading FUNCTION row per planned capture, in caps
      -- order) and re-checks the row kind and formal arity; any other
      -- count or shape refuses explicitly.
      actionLabel <- case
        [info | (cap', info) <- zip caps (take (length caps) privInfos)
              , satAction cap' == satAction cap] of
        [info] | miKind info == Function, miFormalArity info == 1 ->
          Right (miIndex info)
        [_] ->
          Left "scheduling sat action names no private FUNCTION row of this module"
        [] -> Left "scheduling sat site names no planned capture of this spine"
        _ -> Left "scheduling sat site action is ambiguous in this spine"
      wordSlots <- mapM (schedLocal env) (satFreeW cap)
      refSlots <- mapM (schedLocal env) (satFreeR cap)
      let slotEnv = zip (satFreeW cap ++ satFreeR cap) (wordSlots ++ refSlots)
          descPrefix =
            [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
            , FLdcInt actionLabel, FArrayLoad
            , FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
            , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
            ]
          funPrefix =
            [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
            , FLdcInt actionLabel, FArrayLoad
            ]
          captureSite = SatCaptureSite descPrefix funPrefix wSlot rsSlot tSlot actSlot maxLocals
      ops <- satCaptureOps cap slotEnv captureSite
      pure (ops ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0,
                    FLoadRef actSlot, FArrayStore, FLdcInt 2, FIReturn])
    schedCallBudget site = case schedScrut site of
      ScrutExtCall fun args -> callBudgetOf fun args
      _ -> (0, 0)
    callBudgetOf fun args
      | Just k <- key fun, Set.member (LM.identityKey k) (rciBindings rcx) = (0, 0)
      | otherwise = (length [() | arg <- drop 1 args, case arg of AstLitArg _ -> True; AstVar v -> v `elem` wordIds],
          length (drop 1 args) + length [() | AstVar v <- drop 1 args, v /= voidPrimIdentity, v `notElem` wordIds])
    -- Apply staging over lifted\/void actuals, mirroring the
    -- established external-call shape: frames for the trailing
    -- actuals, the first actual staged directly, status returned.
    schedApply env fun args = do
      vals <- mapM (schedValue env) args
      callee <- schedLoad env fun
      case vals of
        [] -> pure (storeRef 0 callee ++ [FLdcInt 1, FIReturn])
        (t, c) : rest -> do
          let push (typ, code) = (if typ == "void" then [] else [FLoadRef 1] ++ code ++
                [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"])
                ++ [FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame"
                      (case typ of "ref" -> "ref"; "word" -> "word"; _ -> "voidFrame") "()Lghcjvm/rts/Info;",
                    FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
              applyEntry = case t of
                "ref" -> "applyRef"
                "word" -> "applyWord"
                _ -> "applyVoid"
              applyDesc = case t of
                "ref" -> "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
                "word" -> "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
                _ -> "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
          pure (concatMap push (reverse rest) ++ [FLoadRef 1] ++ callee ++ c ++
            [FInvokeStatic "ghcjvm.rts.Apply" applyEntry applyDesc, FIReturn])
    schedValue _ (AstVar v) | v == voidPrimIdentity = Right ("void", [])
    schedValue env (AstVar v) = do
      c <- schedLoad env v
      pure (if v `elem` wordIds then "word" else "ref", c)
    schedValue _ (AstLitArg _) = Left "scheduling spine literal argument is outside the family"
    schedLoad env v = case key v of
      Nothing -> case conKey v of
        Just k -> conStatic v k
        Nothing -> do
          s <- schedLocal env v
          pure [FLoadRef s]
      Just k -> do
        unless (case [() | (_, _, Just [AstRep "lifted"], dead) <- Map.findWithDefault [] (astIdentKey v) (rciExtRows rcx), dead /= Just True] of
            [_] -> True; _ -> Set.member (LM.identityKey k) (rciBindings rcx))
          (Left "scheduling spine value lacks a unique lifted source declaration")
        (n, actualKind) <- case Map.lookup (LM.identityKey k) (rciStatics rcx) of
          Nothing -> Left "scheduling spine global value has no static slot"
          Just (slot, kind, 1) -> Right (slot, kind)
          Just _ -> Left "scheduling spine global static lifecycle disagrees with source"
        expectedKind <- case rciSourceOf rcx k of
          Just (_, AstClosure "updatable" "caf" [] [] _ _ Nothing) -> Right "caf"
          Just (_, AstConRhs{}) -> Right "static"
          Just _ -> Left "scheduling spine global source value has no supported static lifecycle"
          Nothing -> case [(arity, lf) | (arity, lf, Just [AstRep "lifted"], dead) <- Map.findWithDefault [] (astIdentKey v) (rciExtRows rcx),
              dead /= Just True, identOrdinal v == Nothing] of
            [(0, "thunk")] -> Right "caf"
            [(0, "constructor")] -> Right "static"
            [(0, "con-worker")] -> Right "static"
            [_] -> Right "closure"
            _ -> Left "scheduling spine global static lacks unique lifted external proof"
        unless (actualKind == expectedKind)
          (Left "scheduling spine global static lifecycle disagrees with source")
        pure [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]
    -- Nullary constructor values (the @True@\/@()@ actuals) ride the
    -- module statics as static definitions, proven by their unique
    -- lifted external declaration exactly like binding values.
    conKey (AstIdent ConstructorEntity (Just u) (Just m) "d" n p o)
      | not (null u), not (null m), not (null n)
      , maybe True (\x -> x >= 0 && x <= 2147483647) o =
          Just (LM.Identity "constructor" u m n "d" (fmap fromInteger o) p)
    conKey _ = Nothing
    conStatic v k = do
      unless (case [lf | (_, lf, Just [AstRep "lifted"], dead) <- Map.findWithDefault [] (astIdentKey v) (rciExtRows rcx), dead /= Just True] of
          [lf] -> lf == "constructor" || lf == "con-worker"
          _ -> False)
        (Left "scheduling spine constructor value lacks a unique lifted static declaration")
      (n, actualKind) <- case Map.lookup (LM.identityKey k) (rciStatics rcx) of
        Nothing -> Left "scheduling spine constructor value has no static slot"
        Just (slot, kind, 1) -> Right (slot, kind)
        Just _ -> Left "scheduling spine constructor static lifecycle disagrees with source"
      unless (actualKind == "static")
        (Left "scheduling spine constructor static lifecycle disagrees with source")
      pure [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]
    schedInfo label = [FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt (fromInteger label), FArrayLoad]
    -- Private methods in privInfos order: one FUNCTION action entry
    -- per sat capture, then one trampoline plus one pop-catch per
    -- @catch#@ tail. The action entry binds the incoming free
    -- environment from the banks (words first, then refs, mirroring
    -- the capture fill order) and runs the sat sub-spine; the
    -- trampoline banks @r1@\/@r0@ behind a reserved VOID marker and
    -- applies the handler; the pop-catch unwinds the compiled frame.
    schedPrivateMethods _doc env maxLocals spines wSlot rsSlot tSlot hSlot caps tails privInfos flat base = do
      let ncaps = length caps
          actionInfos = take ncaps privInfos
          tailInfos = drop ncaps privInfos
      unless (length actionInfos == ncaps && length tailInfos == 2 * length tails)
        (Left "scheduling private rows disagree with the planned captures and catches")
      actionMethods <- mapM (schedActionMethod env maxLocals spines wSlot rsSlot tSlot hSlot caps tails privInfos flat base) (zip caps actionInfos)
      catchMethods <- concat <$> mapM (schedCatchMethods tails privInfos base (length flat) ncaps) (zip [0 :: Int ..] tails)
      pure (actionMethods ++ catchMethods)
    schedActionMethod env maxLocals spines wSlot rsSlot tSlot hSlot caps tails privInfos flat base (cap, info) = do
      let sub = case [s | (sat, s, _) <- spines, schedSatBinder sat == satAction cap] of
                  [s] -> s
                  _ -> []
          subTail = case [st | (sat, _, st) <- spines, schedSatBinder sat == satAction cap] of
                  [st] -> Just st
                  _ -> Nothing
      wordSlots <- mapM (schedLocal env) (satFreeW cap)
      refSlots <- mapM (schedLocal env) (satFreeR cap)
      let bindW i slot = [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt i, FArrayLoadLong, FStoreWord slot]
          bindR i slot = [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt i, FArrayLoad, FStoreRef slot]
          binds = concat (zipWith bindW [0..] wordSlots) ++ concat (zipWith bindR [0..] refSlots)
      body <- case (sub, subTail) of
        ([], Just st) -> schedTailOpsFull env st wSlot rsSlot tSlot hSlot caps tails privInfos base (toInteger (length flat))
        (first : _, _) -> do
          let saved = schedSaved first
          pushes <- concat <$> mapM (\v -> do
            c <- schedLoad env v
            pure ([FLoadRef 1] ++ c ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"])) saved
          ops <- schedScrutineeFull env maxLocals first wSlot rsSlot tSlot hSlot caps privInfos base (length flat)
          let (cw, cr) = schedCallBudget first
          firstLabel <- case [base + 1 + toInteger i | (i, s) <- zip [0 :: Int ..] flat, s == first] of
            [l] -> Right l
            _ -> Left "scheduling sat sub-spine first site has no flat resume label"
          pure (reserveWR "reserve" cw (length saved + 1 + cr) "sat_reserved" ++ binds ++ pushes
            ++ clearBank
            ++ [FLoadRef 1] ++ schedInfo firstLabel ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"] ++ ops)
        _ -> Left "scheduling sat action has no sub-spine and no terminal"
      let withBinds = case (sub, subTail) of
            ([], _) -> binds ++ body
            _ -> body
      pure (FinishedMethod ident owner ("b"++show (miIndex info)) descriptor
        (mrDocHash req) (mrSrcHash req) maxLocals [info]
        (FLabel ("b"++show (miIndex info)) : withBinds))
    schedCatchMethods _tails privInfos base flatLen ncaps (i, _) = do
      let trampLabel = base + 1 + toInteger flatLen + toInteger ncaps + 2 * toInteger i
          popLabel = trampLabel + 1
      trampInfo <- case indexMaybe privInfos (ncaps + 2 * i) of
        Just info -> pure info
        Nothing -> Left "scheduling catch rows disagree with the private traversal order"
      popInfo <- case indexMaybe privInfos (ncaps + 2 * i + 1) of
        Just info -> pure info
        Nothing -> Left "scheduling catch rows disagree with the private traversal order"
      unless (miIndex trampInfo == fromInteger trampLabel && miKind trampInfo == Function
              && miFormalArity trampInfo == 2
              && miIndex popInfo == fromInteger popLabel && miKind popInfo == ReturnPoint)
        (Left "scheduling catch rows disagree with the private traversal order")
      let voidOk = "catch_void_ok_" ++ show trampLabel
          tramp = CatchTrampoline 2 3 voidOk
          trampBody = catchTrampolineOps tramp
      case checkCatchTrampoline trampBody tramp of
        Left why -> Left ("scheduling catch trampoline disagrees with source: " ++ why)
        Right () -> pure ()
      case checkCatchPop catchPopOps of
        Left why -> Left ("scheduling catch pop disagrees with source: " ++ why)
        Right () -> pure ()
      let trampMethod = FinishedMethod ident owner ("b"++show trampLabel) descriptor
            (mrDocHash req) (mrSrcHash req) 4 [trampInfo]
            (FLabel ("b"++show trampLabel) : trampBody)
          popMethod = FinishedMethod ident owner ("b"++show popLabel) descriptor
            (mrDocHash req) (mrSrcHash req) 2 [popInfo] (FLabel ("b"++show popLabel) : catchPopOps)
      pure [trampMethod, popMethod]
    wordIds = [] :: [AstIdent]
    -- Per-method index bundle: every per-operand table probe below
    -- rides this at @O(log N)@ (See Note [B3 Plan Fp Mod Perf]).
    rcx = refCaseIndexOf doc req

-- One source-checked constructor-only let is an ordinary function body,
-- not a local thunk or a new continuation kind. Reserve all outgoing frame
-- space before allocation, while incoming words remain in Fiber.w. The new
-- object is rooted by the allocation helper before Apply reaches a safe point.
lowerConstructorLetMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerConstructorLetMethod doc req alt = do
  plan <- lowerIntConstructorLet doc (mrConstructors req) (rbaIdent alt)
  (_,rhs) <- maybe (Left "constructor-let source entry missing") Right (source doc (rbaIdent alt))
  label <- sourceLabel doc (rbaIdent alt)
  unless (case alt of RefBodyAlt{} -> True; _ -> False)
    (Left "constructor-let body must not carry return points")
  let count = length (argsOf rhs)
      owner = iclOwner plan
      info = MethodInfo (fromInteger label) Function ("b"++show label) count count 0 0 0 False
  unless (rbaKind alt == Function && rbaArity alt == count && rbaArgSpells alt == replicate count "int"
      && rbaResultReps alt == ["lifted"] && null (rbaCaptures alt)
      && rbaLabel alt == label && rbaInfoIndex alt == fromInteger label
      && rbaRefs alt == caseGlobalRefs (bodyOf rhs))
    (Left "constructor-let body alternative disagrees with source")
  callee <- closureStatic owner (iclTailCallee plan)
  dictionary <- maybe (Left "constructor-let dictionary is not a full binding") (closureStatic owner) (key (iclTailDictionary plan))
  let loads = concat [ [FLoadRef 1,FGetField fiber "w" "[J",FLdcInt n,FArrayLoadLong,FStoreWord (2+2*n)] | n <- [0..count-1]]
      publish = [FLoadRef 1,FLoadRef (iclReferenceLocal plan),FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
        ,FLoadRef 1,FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
        ,FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
      apply = [FLoadRef 1] ++ callee ++ dictionary ++
        [FInvokeStatic "ghcjvm.rts.Apply" "applyRef" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I",FIReturn]
      code = FLabel ("b"++show label) : reserveWR "reserve" 0 2 "constructor_reserved"
        ++ loads ++ emitIntConstructorAllocation plan ++ publish ++ apply
  pure [FinishedMethod (rbaIdent alt) owner ("b"++show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) (iclMaxLocals plan) [info] code]
  where
    closureStatic owner ident = do
      declaration <- case [e | e@(AstExternal i _ _ _ _ _) <- astExternals doc,key i == Just ident] of
        [e@(AstExternal _ _ _ _ (Just [AstRep "lifted"]) dead)] | dead /= Just True -> Right e
        _ -> Left "constructor-let tail value lacks a unique lifted external declaration"
      let expectedKind = case declaration of
            AstExternal _ 0 "thunk" _ _ _ -> "caf"
            AstExternal _ 0 "constructor" _ _ _ -> "static"
            _ -> "closure"
      unless (LM.identOrd ident == Nothing && [LM.staticEntryKind row | row <- mrStatics req,LM.staticEntryId row==ident] == [expectedKind])
        (Left "constructor-let static value lifecycle disagrees with source")
      slot <- case [n | (n,row)<-zip [0..] (mrStatics req),LM.staticEntryId row==ident] of
        [n] -> Right n
        _ -> Left "constructor-let tail value lacks one static slot"
      pure [FLoadRef 0,FGetField owner "statics" "[Ljava/lang/Object;",FLdcInt slot,FArrayLoad]

fiber :: String
fiber = "ghcjvm.rts.Fiber"
bankRef :: Int -> [FinishedOp]
bankRef n = [FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt n,FArrayLoad]
-- | One word-bank load: the incoming machine word at the bank slot.
bankWord :: Int -> [FinishedOp]
bankWord n = [FLoadRef 1,FGetField fiber "w" "[J",FLdcInt n,FArrayLoadLong]
-- | Declared representations by identifier across formals and a body:
-- case and alternative binders plus plain and join lets. The free-set
-- argument in 'lowerRefCaseMethods' needs exact spellings for the
-- own-call contract; shadowing reuses the innermost declaration.
repEnvOf :: [AstBinder] -> AstExpr -> [(AstIdent, [AstRep])]
repEnvOf formals body =
  [(binderIdent b, binderReps b) | b <- formals] ++ go body
  where
    go (AstCase s b _ as) = go s ++ [(binderIdent b, binderReps b)]
      ++ concat [[(binderIdent x, binderReps x) | x <- bs] ++ go r | AstAlt _ bs r <- as]
    go (AstLet _ binds bd) = concatMap goBind binds ++ go bd
    go (AstLetNoEscape _ binds bd) = concatMap goBind binds ++ go bd
    go (AstTick _ bd) = go bd
    go _ = []
    goBind (AstBind b rhs) = (binderIdent b, binderReps b) : goRhs rhs
    goRhs rhs@AstClosure{} = go (closureBody rhs)
    goRhs _ = []
storeRef :: Int -> [FinishedOp] -> [FinishedOp]
storeRef n c = [FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt n]++c++[FArrayStore]
reserveWR :: String -> Int -> Int -> String -> [FinishedOp]
reserveWR helper w r label = [FLoadRef 1,FLdcInt w,FLdcInt r,FInvokeVirtual fiber helper "(II)Z",FIfNe label,
  FLoadRef 1,FInvokeVirtual fiber "reserveFailed" "()I",FIReturn,FLabel label]

storeWord :: Int -> [FinishedOp] -> [FinishedOp]
storeWord n c = [FLoadRef 1,FGetField fiber "w" "[J",FLdcInt n]++c++[FArrayStoreLong]
