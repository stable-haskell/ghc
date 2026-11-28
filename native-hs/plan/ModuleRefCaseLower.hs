-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded source-derived REF/boxed-Int cases and constructor-only lets.
-- Every suspension owns an explicit
-- return point; Java locals are reconstructed from incoming banks and saved
-- stack payloads. External callable shapes are never guessed: Apply consumes
-- source-proven lifted values and the source case proves its result lanes.
module ModuleRefCaseLower
  ( unboxedCaseConstructor, caseShape, supportedCaseShape, caseMethodInfos, casePrivateInfos, caseResumeLayout, caseGlobalRefs, entryKind, lowerRefCaseMethods, schedPrivateCount, caseSpineScopes, requestSpineScopes, sourceLabel ) where

import ModuleGlobalRefs (caseGlobalRefs)
import ModuleParkedInputLower (parkedInputShape, parkedBlockLayout, parkedPrivateCount)
import ModuleLocalFunctionInfo (deriveLexicalInfosWithMembers, lexicalRouteIsStandalone)
import ModulePrivateInfo (closedLetSource, closedLetMethods)
import Control.Monad (unless)
import Data.List (elemIndex)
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

key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
key _ = Nothing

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
    -- downstream). Unboxed formals stay out: the entry never spills
    -- the word bank to slots.
    oldResult = case source doc ident of
      Just (_,AstClosure "reentrant" _ [] args@(_:_) AstCase{} (Just reps) _) ->
        reps `elem` [[],[AstRep "lifted"]]
          && all (\b -> binderReps b `elem` [[],[AstRep "lifted"]]) args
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

wordLocals :: AstRhs -> [AstIdent]
wordLocals rhs = [binderIdent b | b <- argsOf rhs ++ binders (bodyOf rhs),binderReps b == [AstRep "int"]]
  where
    binders (AstCase scrut b _ as) = b : binders scrut ++ concat [bs ++ binders r | AstAlt _ bs r <- as]
    binders _ = []

canonical :: Entity -> String -> AstIdent -> Bool
canonical entity name i = identEntity i == entity && identName i == name
  && identUnit i == Just "ghc-internal" && identModule i == Just "GHC.Internal.Types"
  && identNamespace i == (if entity == ConstructorEntity then "d" else "t")
  && identParent i == Nothing && identOrdinal i == Nothing

free :: AstExpr -> [AstIdent]
free e = ordNubIdent $ case e of
  AstApp f as -> [v | v <- f : [a | AstVar a <- as], key v == Nothing, v /= voidPrimIdentity]
  AstCon _ as _ -> [v | AstVar v <- as, key v == Nothing, v /= voidPrimIdentity]
  AstCase s b _ as -> free s ++ concat
    [filter (`notElem` (binderIdent b : map binderIdent bs)) (free r) | AstAlt _ bs r <- as]
  _ -> []

-- Unboxed products are bank contracts, never boxed constructor-table rows:
-- the void/unit workers plus the parked awaitPark status snapshot triple.
unboxedCaseConstructor :: AstConstructor -> Bool
unboxedCaseConstructor (AstConstructor con tc tag arity (UnboxedLayout "tuple")) =
  tag == 1 && ((canonical ConstructorEntity "(##)" con && canonical TyconEntity "Unit#" tc && arity == 0)
    || (canonical ConstructorEntity "MkSolo#" con && canonical TyconEntity "Solo#" tc && arity == 1)
    || (canonical ConstructorEntity "(#,,#)" con && canonical TyconEntity "Tuple3#" tc && arity == 3))
unboxedCaseConstructor _ = False

-- Source preorder allocates one ResumeBlock per case, not per branch.
data Point = Point AstExpr [AstIdent] Int deriving (Eq, Show)
points :: AstExpr -> Either String [Point]
points e = case e of
  AstCase scrut b typ alts -> do
    unless (not (null alts)) (Left "REF case has no alternatives")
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
      AlgAlt _ -> do
        unless (case alts of
          [AstAlt DefaultAlt [] _] -> True
          _ -> False) (Left "REF case alternatives are outside default dispatch")
        Right 1
      MultiAlt n | n == 0 || n == 1 -> do
        case alts of
          [AstAlt (DataAlt con) bs _] -> do
            unless (canonical ConstructorEntity (if n == 0 then "(##)" else "MkSolo#") con
                && length bs == fromInteger n
                && all ((== [AstRep "lifted"]) . binderReps) bs)
              (Left "REF multi case does not prove its unboxed result lanes")
            Right (fromInteger n)
          _ -> Left "REF multi case needs one source data alternative"
      _ -> Left "REF case type is outside the bounded family"
    unless (case scrut of AstApp{} -> True; _ -> False)
      (Left "REF case scrutinee is not an application")
    let saved = ordNubIdent (concat [filter (`notElem` (binderIdent b : map binderIdent bs)) (free r)
                            | AstAlt _ bs r <- alts])
    rest <- concat <$> mapM (\(AstAlt _ _ r) -> points r) alts
    unless (isInt typ || null saved || all (\(AstAlt _ bs r) -> all (`notElem` free r) (binderIdent b:map binderIdent bs)) alts)
      (Left "REF saved-reference case requires its incoming result to be discarded")
    unless (length saved <= 1) (Left "REF case supports at most one saved reference")
    pure (Point e saved incoming : rest)
  AstApp{} -> Right []
  AstCon{} -> Right []
  _ -> Left "REF case body contains unsupported control flow"

isInt :: AstAltType -> Bool
isInt (AlgAlt tc) = canonical TyconEntity "Int" tc
isInt _ = False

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
  validateSource doc rhs
  ps <- points (bodyOf rhs)
  let wordsSaved = wordLocals rhs
  let layout = [(incoming,length [v | v <- saved,v `notElem` wordsSaved],length [v | v <- saved,v `elem` wordsSaved]) | Point _ saved incoming <- ps]
  if entryKind rhs == Thunk then do
    unless (layout == [(1,0,0),(1,0,1)] && all (\(Point e _ _) -> case e of AstCase _ _ typ _ -> isInt typ; _ -> False) ps)
      (Left "boxed Int CAF requires exactly two cases and one saved outer word")
    else unless (null ps || null wordsSaved) (Left "word cases require the boxed Int CAF family")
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
  let entry = MethodInfo (fromInteger base) (entryKind rhs) ("b"++show base) (length (argsOf rhs)) (length [() | b <- argsOf rhs,binderReps b == [AstRep "int"]])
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
validateSource :: AstDoc -> AstRhs -> Either String ()
validateSource doc rhs = walk (argsOf rhs) (maybe [] id (repsOf rhs)) (bodyOf rhs)
  where
    lifted = [AstRep "lifted"]
    -- A dead-end marker never decides representation lookup: a
    -- bottoming external GHC proved never to return (such as
    -- 'GHC.Internal.Err.error') still declares its value
    -- representations, and reads of it replay those declared facts.
    lookupRep scope v = case [binderReps b | b <- scope,binderIdent b == v] of
      [rs] -> Right rs
      _ -> case [rs | AstExternal i _ _ _ (Just rs) _ <- astExternals doc,i == v] of
        [rs] | identOrdinal v == Nothing -> Right rs
        _ -> case [binderReps b | AstBindGroup _ [AstBind b _] <- astItems doc,binderIdent b == v] of
          [rs] -> Right rs
          _ -> Left "REF case operand lacks a unique in-scope source declaration"
    actual _ (AstVar v) | v == voidPrimIdentity = Right []
    actual scope (AstVar v) = lookupRep scope v
    actual _ (AstLitArg l) = do _ <- staticWordLiteral l; pure [AstRep "int"]
    walk scope expected expr = case expr of
      AstCase scrut b typ alts -> do
        incoming <- case typ of
          AlgAlt tc | canonical TyconEntity "List" tc || canonical TyconEntity "Int" tc -> Right lifted
          -- Any other algebraic scrutinee keeps the lifted incoming
          -- contract: a DEFAULT-only nest evaluates its scrutinee
          -- for effect and falls through without unpacking.
          AlgAlt _ -> Right lifted
          MultiAlt n | n `elem` [0,1] -> Right (if n == 0 then [] else lifted)
          _ -> Left "REF case result representation is outside family"
        walk scope incoming scrut
        mapM_ (branch scope expected b typ) alts
      AstApp fun args -> do
        reps <- mapM (actual scope) args
        unless (all (\r -> r `elem` [[],lifted,[AstRep "int"]]) reps)
          (Left "REF case argument representation is outside family")
        case source doc =<< key fun of
          Just (_,target@AstClosure{}) -> do
            unless (closureUpdate target == "reentrant" && null (closureFree target)
                && length args == length (argsOf target)
                && reps == map binderReps (argsOf target)
                && Just expected == repsOf target)
              (Left "REF case own call disagrees with source formal/result contract")
          _ | null args -> do
                rs <- lookupRep scope fun
                unless (rs == lifted && expected == lifted)
                  (Left "REF local enter does not prove lifted result")
            | key fun /= Nothing -> do
                rs <- lookupRep scope fun
                unless (rs == lifted) (Left "REF external callee is not a lifted source value")
            | otherwise -> Left "REF case local higher-order application is outside family"
      AstCon con args _ -> do
        unless (canonical ConstructorEntity (if null expected then "(##)" else "MkSolo#") con
            && expected `elem` [[],lifted] && length args == length expected)
          (Left "REF unboxed return disagrees with enclosing result contract")
        rs <- mapM (actual scope) args
        unless (all (== lifted) rs) (Left "REF unboxed return operand is not lifted")
        requireUnboxed con
      _ -> Left "REF case contains unsupported effect/control flow"
    branch scope expected binder typ (AstAlt con bs body) = do
      unless (binderReps binder `elem` [[],lifted] && all (\b -> binderReps b == lifted || (isInt typ && binderReps b == [AstRep "int"])) bs)
        (Left "REF case binder representation is outside family")
      case (typ,con) of
        (MultiAlt n,DataAlt c) -> do
          unless (length bs == fromInteger n && canonical ConstructorEntity (if n==0 then "(##)" else "MkSolo#") c)
            (Left "REF unboxed alternative contract disagrees")
          requireUnboxed c
        (AlgAlt tc,DataAlt c) | canonical TyconEntity "Int" tc -> case
          [(ty,tag,arity,layout) | AstConstructor ci ty tag arity layout <- astConstructors doc,ci==c] of
          [(ty,tag,1,FieldReps [AstRep "int"])] | ty == tc, canonical ConstructorEntity "I#" c
            , length bs == 1, map binderReps bs == [[AstRep "int"]]
            , [tags] <- [ts | AstTycon ti ts <- astTycons doc,ti==tc], tags == [(c,tag)] -> Right ()
          _ -> Left "Int case lacks unique source I# field/tag/tycon proof"
        (AlgAlt tc,DataAlt c) -> case
          [(ty,reps) | AstConstructor ci ty _ _ (FieldReps reps) <- astConstructors doc,ci==c] of
          [(ty,reps)] | ty == tc, reps == map (const (AstRep "lifted")) bs
            , (canonical ConstructorEntity "[]" c && null bs)
              || (canonical ConstructorEntity ":" c && length bs==2) -> Right ()
          _ -> Left "REF List pattern lacks matching source constructor fields"
        (AlgAlt _,DefaultAlt) | null bs -> Right ()
        _ -> Left "REF case alternative is outside family"
      walk (bs ++ binder : scope) expected body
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
  validateSource doc rhs
  ps <- points (bodyOf rhs)
  expectedLabel <- sourceLabel doc ident
  let resumes = bodyAltResumes alt
  unless (case (null ps,alt) of (True,RefBodyAlt{}) -> True; (False,RefCaseBodyAlt{}) -> True; _ -> False)
    (Left "case alternative constructor disagrees with source suspension count")
  unless (all (\r -> case r of CaseResume{} -> True; CaseWordResume{} -> crSavedW r == 1 && crSavedR r == 0 && crIncomingR r == 1; CaseWordResultResume{} -> False) resumes)
    (Left "word case resume variant must claim exactly one saved word")
  unless (rbaLabel alt == expectedLabel && rbaInfoIndex alt == fromInteger expectedLabel
      && map crLabel resumes == [expectedLabel+1 .. expectedLabel+toInteger (length ps)])
    (Left "REF case labels disagree with source block allocation")

  unless (length resumes == length ps && (not (null resumes) || not (null (wordLocals rhs))))
    (Left "REF case resume count disagrees with source")
  layout <- caseResumeLayout doc ident
  unless ([(crIncomingR r,crSavedR r,crSavedW r) | r <- resumes] == layout)
    (Left "REF case resume liveness disagrees with source")
  let formals = argsOf rhs
      spells = [case binderReps b of [] -> "void"; [AstRep "int"] -> "int"; _ -> "lifted" | b <- formals]
  unless (all (\b -> binderReps b `elem` [[],[AstRep "lifted"],[AstRep "int"]]) formals
      && rbaKind alt == (entryKind rhs) && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == map repSpelling (maybe [] id (repsOf rhs))
      && rbaRefs alt == caseGlobalRefs (bodyOf rhs) && null (rbaCaptures alt))
    (Left "REF case entry metadata disagrees with source")
  unless (length (ordNubIdent (map binderIdent formals ++ locals (bodyOf rhs))) <= 62)
    (Left "REF case local bank exceeds bounded slot count")
  let allIds = ordNubIdent (map binderIdent formals ++ locals (bodyOf rhs))
      slots = scanl (\slot v -> slot + if v `elem` wordIds then 2 else 1) 2 allIds
      env = zip allIds slots
      maxLocals = 1 + last slots
      pointLabels = zip ps resumes
      -- Reserve while incoming banks and the old explicit frame still
      -- own every semantic root. Failure leaves that frame untouched;
      -- success stages locals/frames without another reservation.
      method label info prefix expr = do
        code <- emit env pointLabels expr
        pure (FinishedMethod ident owner ("b"++show label) descriptor
          (mrDocHash req) (mrSrcHash req) maxLocals [info] (FLabel ("b"++show label) : reservation expr ++ prefix ++ code))
  entryLoads <- concat <$> mapM (\(n,b) -> do
    slot <- local env (binderIdent b)
    pure (bankRef n ++ [FStoreRef slot]))
    (zip [0..] [b | b <- formals, binderReps b == [AstRep "lifted"]])
  entry <- method (rbaLabel alt)
    (MethodInfo (rbaInfoIndex alt) (rbaKind alt) ("b"++show (rbaLabel alt)) (length formals) (length [() | b <- formals,binderReps b == [AstRep "int"]])
      (length [() | b <- formals,binderReps b == [AstRep "lifted"]]) 0 0 False)
    entryLoads (bodyOf rhs)
  rest <- mapM (resumeMethod env pointLabels) pointLabels
  expectedInfos <- caseMethodInfos doc ident
  unless (concatMap fmInfos (entry:rest) == expectedInfos) (Left "REF case emitted infos disagree with source")
  pure (entry : rest)
  where
    wordIds = case source doc (rbaIdent alt) of Just (_,rhs) -> wordLocals rhs; _ -> []
    ident = rbaIdent alt
    owner = "hs/" ++ astUnit doc ++ "/" ++ map (\c -> if c == '.' then '/' else c) (astModule doc)
    descriptor = "(Lghcjvm/rts/Fiber;)I"
    local env v = maybe (Left "REF case local has no source slot") Right (lookup v env)
    resumeMethod env ps (Point e saved incoming,r) = case e of
      AstCase _ binder typ alts -> do
        pops <- concat <$> mapM (\v -> do
          s <- local env v
          pure (if v `elem` wordIds then
            [FLoadRef 1,FInvokeVirtual fiber "popW" "()J",FStoreWord s] ++ storeWord 0 [FLoadWord s]
            else [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FStoreRef s] ++ storeRef 0 [FLoadRef s])) (reverse saved)
        let prefix = [FLoadRef 1,FInvokeVirtual fiber "popR" "()Ljava/lang/Object;",FPop] ++ pops
            info = MethodInfo (fromInteger (crLabel r)) ReturnPoint ("b"++show (crLabel r)) incoming 0 incoming (crSavedW r) (crSavedR r) False
        branch <- branches env typ binder alts
        -- Branches may themselves suspend; emit each RHS with the same
        -- source-derived label environment rather than flattening cases.
        codes <- mapM (\(name,setup,rhs) -> do c <- emit env ps rhs; pure (FLabel name:setup++c)) branch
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
          (mrDocHash req) (mrSrcHash req) (maximum (2:[s + if v `elem` wordIds then 3 else 2 | (v,s)<-env])) [info]
          (FLabel ("b"++show (crLabel r)):branchReservation alts++prefix++dispatch++concat codes))
      _ -> Left "REF resume source is not a case"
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
    emit env ps expr = case expr of
      AstCase scrut _ _ _ -> case [(saved,r) | (Point e saved _,r) <- ps,e == expr] of
        [(saved,r)] -> do
          values <- mapM (\v -> do c <- loadVar env v; pure (v,c)) saved
          call <- callCode env scrut
          pure (concat [ [FLoadRef 1]++v++[FInvokeVirtual fiber (if ident_ `elem` wordIds then "pushW" else "pushR") (if ident_ `elem` wordIds then "(J)V" else "(Ljava/lang/Object;)V")] | (ident_,v) <- values]
            ++ [FLoadRef 1]++ownInfo (crLabel r)++[FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]++call)
        _ -> Left "REF case has no unique resume placement"
      AstApp{} -> callCode env expr
      AstCon con args _ | any (\n -> canonical ConstructorEntity n con) ["(##)","MkSolo#"] -> do
        vals <- mapM (value env) args
        unless (length vals <= 1 && all ((=="ref").fst) vals) (Left "REF unboxed result shape disagrees")
        pure (concat [storeRef n c | (n,(_,c)) <- zip [0..] vals]++[FLdcInt 2,FIReturn])
      _ -> Left "REF unsupported result expression"
    callCode env (AstApp fun args)
      | null args, key fun == Nothing = do
          c <- loadVar env fun; pure (storeRef 0 c++[FLdcInt 1,FIReturn])
      | Just target <- key fun, target `elem` map mbId (mrBindings req) = do
          b <- case [b | b <- mrBindings req,mbId b == target] of [b] -> Right b; _ -> Left "REF local call declaration missing"
          vals <- mapM (value env) args
          unless (mbKind b == LM.KindFunction && mbArity b == Just (toInteger (length args))
              && mbArgReps b == Just [case t of "ref" -> "lifted"; "void" -> "void"; _ -> "int" | (t,_) <- vals])
            (Left "REF own call formal contract disagrees")
          label <- maybe (Left "REF own call label missing") Right (mbLabel b)
          pure (concat [storeWord n c | (n,(_,c)) <- zip [0..] (filter ((=="word").fst) vals)]
            ++ concat [storeRef n c | (n,(_,c)) <- zip [0..] (filter ((=="ref").fst) vals)]
            ++[FLoadRef 1]++ownInfo label++[FPutField fiber "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn])
      | otherwise = do
          callee <- loadVar env fun
          unless (case args of AstVar first:_ -> key first /= Nothing || first == voidPrimIdentity || first `elem` wordIds; _ -> True)
            (Left "REF external Apply first actual is not a rooted static or word")
          vals <- mapM (value env) args
          case vals of
            [] -> pure (storeRef 0 callee++[FLdcInt 1,FIReturn])
            (t,c):rest -> do
              let push (typ,code) = (if typ == "void" then [] else [FLoadRef 1]++code++
                    [FInvokeVirtual fiber (if typ=="ref" then "pushR" else "pushW") (if typ=="ref" then "(Ljava/lang/Object;)V" else "(J)V")])
                    ++[FLoadRef 1,FInvokeStatic "ghcjvm.rts.ApplyFrame" (case typ of "ref"->"ref";"word"->"word";_->"voidFrame") "()Lghcjvm/rts/Info;",FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
              pure (concatMap push (reverse rest)++[FLoadRef 1]++callee++c++
                [FInvokeStatic "ghcjvm.rts.Apply" (case t of "ref"->"applyRef";"word"->"applyWord";_->"applyVoid")
                  (case t of "ref"->"(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I";"word"->"(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I";_->"(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),FIReturn])
    callCode _ _ = Left "REF case call is not source application"
    value _ (AstVar v) | v == voidPrimIdentity = Right ("void",[])
    value env (AstVar v) = do c <- loadVar env v; pure (if v `elem` wordIds then "word" else "ref",c)
    value _ (AstLitArg l) = do w <- staticWordLiteral l; pure ("word",[FLdcLong w])
    loadVar env v = case key v of
      Nothing -> do s <- local env v; pure [if v `elem` wordIds then FLoadWord s else FLoadRef s]
      Just k -> do
        -- A dead-end marker never decides value identity or static
        -- lifecycle: a bottoming global still declares its lifted
        -- value and lifecycle facts, and loads replay those facts.
        unless (case [() | AstExternal i _ _ _ (Just [AstRep "lifted"]) _ <- astExternals doc,i==v] of
            [_] -> True; _ -> k `elem` map mbId (mrBindings req))
          (Left "REF value lacks unique lifted source declaration")
        n <- maybe (Left "REF global value has no static slot") Right (elemIndex k (map LM.staticEntryId (mrStatics req)))
        expectedKind <- case source doc k of
          Just (_,AstClosure "updatable" "caf" [] [] _ _ _) -> Right "caf"
          Just (_,AstConRhs{}) -> Right "static"
          Just _ -> Left "REF global source value has no supported static lifecycle"
          Nothing -> case [(arity,lf) | AstExternal i arity lf _ (Just [AstRep "lifted"]) _ <- astExternals doc,
              i==v,identOrdinal i==Nothing] of
            [(0,"thunk")] -> Right "caf"
            [(0,"constructor")] -> Right "static"
            [_] -> Right "closure"
            _ -> Left "REF global static lacks unique lifted external proof"
        unless ([LM.staticEntryKind row | row <- mrStatics req,LM.staticEntryId row==k] == [expectedKind])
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
          w = maximum (0:map fst budgets)
          r = maximum (0:map snd budgets)
      in if w+r == 0 then [] else reserveWR "reserveCurrentSegment" w r "case_reserved"
    budget expr = case expr of
      AstCase scrut _ _ _ ->
        let saved = case points expr of Right (Point _ ss _:_) -> ss; _ -> []
            (w,r) = callBudget scrut
        in (w+length [v | v<-saved,v `elem` wordIds],r+length [v | v<-saved,v `notElem` wordIds]+1)
      AstApp{} -> callBudget expr
      _ -> (0,0)
    callBudget (AstApp fun args)
      | Just k <- key fun, k `elem` map mbId (mrBindings req) = (0,0)
      | otherwise = (length [() | arg <- drop 1 args, case arg of AstLitArg _ -> True; AstVar v -> v `elem` wordIds],
          length (drop 1 args) + length [() | AstVar v <- drop 1 args,v/=voidPrimIdentity,v `notElem` wordIds])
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
      nextCont j = case snd (flatPos !! j) of
        Nothing -> case [(s, l) | (k, ((s, Nothing), l)) <- zip [0 :: Int ..] (zip flatPos flatLabels), k > j] of
          ((s, l) : _) -> Right (Left (s, l))
          [] -> Right (Right tailV)
        Just sat -> case [(s, l) | (k, ((s, Just sat'), l)) <- zip [0 :: Int ..] (zip flatPos flatLabels), k > j, sat' == sat] of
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
  rest <- mapM (\(j, (site, live, r)) -> schedResume schedEnv schedMaxLocals site live r (nexts !! j) wordsSlot refsSlot tagsSlot handlerSlot caps catchTails privInfos (fromInteger base) (toInteger (length flat)))
    (zip [0 :: Int ..] (zip3 flat liveAfters resumes))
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
          ++ [FLoadRef 1] ++ schedInfo (toInteger popLabel) ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]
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
      | Just k <- key fun, k `elem` map mbId (mrBindings req) = (0, 0)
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
        unless (case [() | AstExternal i _ _ _ (Just [AstRep "lifted"]) dead <- astExternals doc, i == v, dead /= Just True] of
            [_] -> True; _ -> k `elem` map mbId (mrBindings req))
          (Left "scheduling spine value lacks a unique lifted source declaration")
        n <- maybe (Left "scheduling spine global value has no static slot") Right (elemIndex k (map LM.staticEntryId (mrStatics req)))
        expectedKind <- case source doc k of
          Just (_, AstClosure "updatable" "caf" [] [] _ _ Nothing) -> Right "caf"
          Just (_, AstConRhs{}) -> Right "static"
          Just _ -> Left "scheduling spine global source value has no supported static lifecycle"
          Nothing -> case [(arity, lf) | AstExternal i arity lf _ (Just [AstRep "lifted"]) dead <- astExternals doc,
              i == v, dead /= Just True, identOrdinal i == Nothing] of
            [(0, "thunk")] -> Right "caf"
            [(0, "constructor")] -> Right "static"
            [(0, "con-worker")] -> Right "static"
            [_] -> Right "closure"
            _ -> Left "scheduling spine global static lacks unique lifted external proof"
        unless ([LM.staticEntryKind row | row <- mrStatics req, LM.staticEntryId row == k] == [expectedKind])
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
      unless (case [lf | AstExternal i _ lf _ (Just [AstRep "lifted"]) dead <- astExternals doc, i == v, dead /= Just True] of
          [lf] -> lf `elem` ["constructor", "con-worker"]
          _ -> False)
        (Left "scheduling spine constructor value lacks a unique lifted static declaration")
      n <- maybe (Left "scheduling spine constructor value has no static slot") Right (elemIndex k (map LM.staticEntryId (mrStatics req)))
      unless ([LM.staticEntryKind row | row <- mrStatics req, LM.staticEntryId row == k] == ["static"])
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
      catchMethods <- concat <$> mapM (schedCatchMethods tails privInfos (toInteger base) (length flat) ncaps) (zip [0 :: Int ..] tails)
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
            ++ [FLoadRef 1] ++ schedInfo (toInteger firstLabel) ++ [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"] ++ ops)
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
          trampInfo = privInfos !! (ncaps + 2 * i)
          popInfo = privInfos !! (ncaps + 2 * i + 1)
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
storeRef :: Int -> [FinishedOp] -> [FinishedOp]
storeRef n c = [FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt n]++c++[FArrayStore]
reserveWR :: String -> Int -> Int -> String -> [FinishedOp]
reserveWR helper w r label = [FLoadRef 1,FLdcInt w,FLdcInt r,FInvokeVirtual fiber helper "(II)Z",FIfNe label,
  FLoadRef 1,FInvokeVirtual fiber "reserveFailed" "()I",FIReturn,FLabel label]

storeWord :: Int -> [FinishedOp] -> [FinishedOp]
storeWord n c = [FLoadRef 1,FGetField fiber "w" "[J",FLdcInt n]++c++[FArrayStoreLong]
