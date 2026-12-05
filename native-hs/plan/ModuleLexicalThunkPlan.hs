-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed source facts for ordinary local thunks and their continuations.
-- No labels, public binding identities, callable imports or bytecode are
-- invented here. Paths follow let RHS=0/tail=1 and case scrutinee=0/alt=1.
-- A thunk path identifies its allocating let, matching PrivateInfo paths.
module ModuleLexicalThunkPlan
 ( LexicalPlan (..), LexicalThunk (..), LexicalCapture (..), LexicalCase (..)
 , LexicalLiteral (..), thunkSourceArity, thunkIncomingWords, thunkIncomingRefs
 , LocalFunction (..), LocalFunctionGroup (..), LocalFunctionCapture (..)
 , LocalFunctionPathStep (..)
 , LocalClosureEnvironment (..), analyzeLocalFunctionGroups
 , analyzeLocalFunctionGroupsIn, docLocalFunctionGroups, ownerHasStaticGroups
 , deriveLocalClosureEnvironments, lowerKnownCaptureList
 , analyzeLexicalThunkPlan
 , closedFunctionValue, docClosedValueFunctions
 , lifted, word, capture, lookupLocal, canonical, free
 , ordNubOn, allUniqueOn, censusBanks, firstWinsIx
 , ScopeIx, scopeIxFrom, scopeIxExtend, lookupLocalIx
 , FactsD, factsD ) where
import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)

data LexicalCapture=LexicalCapture
 { captureIdentity :: AstIdent, captureReps :: [AstRep] } deriving (Eq,Show)
data LexicalThunk=LexicalThunk
 { thunkLocal :: AstIdent, thunkPath :: [Int], thunkCaptures :: [LexicalCapture]
 , thunkBody :: AstExpr } deriving (Eq,Show)
data LexicalCase=LexicalCase
 { caseEntry :: Maybe AstIdent, casePath :: [Int]
 , caseIncoming :: [AstRep], caseSaved :: [LexicalCapture] } deriving (Eq,Show)
data LexicalLiteral=LexicalLiteral
 { literalEntry :: Maybe AstIdent, literalPath :: [Int], literalHexBytes :: String } deriving (Eq,Show)
data LexicalPlan=LexicalPlan
 { lexicalOwner :: LM.Identity, lexicalThunks :: [LexicalThunk]
 , lexicalCases :: [LexicalCase], lexicalLiterals :: [LexicalLiteral] } deriving (Eq,Show)
-- Logical Haskell arity remains zero; execution banks describe the stored
-- environment loaded by Thunk.beginEvaluation, not new source call arguments.
thunkSourceArity :: LexicalThunk -> Int
thunkSourceArity _=0
thunkIncomingWords,thunkIncomingRefs :: LexicalThunk -> Int
thunkIncomingWords=count word . thunkCaptures
thunkIncomingRefs=count lifted . thunkCaptures
type Scope=[LexicalCapture]
type Facts=([LexicalThunk],[LexicalCase],[LexicalLiteral])

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). Order-preserving 'ordNubOn' and
-- 'allUniqueOn' over a strict 'Set' index (keyed on 'show' spellings:
-- 'AstIdent' is 'Eq'-only) replace the quadratic 'nub' loops;
-- 'factsD' threads 'Facts' as a difference list so nested 'append'
-- folds compose in O(1) instead of re-copying the left spine;
-- 'censusBanks' fuses the INT/REF/unsupported triple count into one
-- pass; 'firstWinsIx'/'scopeIxFrom' index association scopes with
-- exact first-row 'lookup' semantics (duplicates included); and
-- per-call 'Set'/'Map' indexes replace repeated table scans. Emission
-- order and refusal behavior are unchanged.
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member (keyOf x) seen = go seen xs
      | otherwise = x : go (Set.insert (keyOf x) seen) xs
allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool
allUniqueOn keyOf = go Set.empty
  where
    go _ [] = True
    go seen (x : xs) =
      let k = keyOf x in not (Set.member k seen) && go (Set.insert k seen) xs
-- | Difference-list 'Facts': 'factsD' lifts one emission, '(.)'
-- replaces 'append', and the result is finalized with @($ ([],[],[]))@.
type FactsD=Facts -> Facts
factsD :: Facts -> FactsD
factsD (a,b,c) (x,y,z)=(a++x,b++y,c++z)
-- | One-pass INT/REF/unsupported census over captures.
censusBanks :: [LexicalCapture] -> (Int, Int, Int)
censusBanks = foldr countRep (0, 0, 0)
  where
    countRep c (ni, nr, no)
      | captureReps c == [AstRep "int"] = (ni + 1, nr, no)
      | captureReps c == [AstRep "lifted"] = (ni, nr + 1, no)
      | otherwise = (ni, nr, no + 1)
-- | First-wins index over a scope association list: 'Map.fromList'
-- keeps the last row, so the input is reversed once to preserve the
-- exact 'lookup' first-row semantics on all inputs.
firstWinsIx :: [(AstIdent, [AstRep])] -> Map.Map String [AstRep]
firstWinsIx visible = Map.fromList [(show ident, reps) | (ident, reps) <- reverse visible]
-- | Scope index with exact 'lookupLocal' semantics: singleton lists
-- match exactly one scope row, so missing and ambiguous rows refuse
-- exactly as before on all inputs.
type ScopeIx=Map.Map String [LexicalCapture]
scopeIxFrom :: Scope -> ScopeIx
scopeIxFrom scope = Map.fromListWith (++) [(show (captureIdentity c), [c]) | c <- scope]
scopeIxExtend :: [LexicalCapture] -> ScopeIx -> ScopeIx
scopeIxExtend caps ix = foldr (\c m -> Map.insertWith (++) (show (captureIdentity c)) [c] m) ix caps
lookupLocalIx :: ScopeIx -> AstIdent -> Either String LexicalCapture
lookupLocalIx ix ident = case Map.lookup (show ident) ix of
  Just [c] -> Right c
  _ -> Left "lexical local/capture is missing or ambiguous in source scope"

-- | One source-known local function.  Its source capture list remains intact;
-- the physical environment is a separately derived closure-converted vector.
-- Local function identities never become runtime REF values, except through
-- the closed-function-value lane below: a genuinely closed function carries
-- an empty physical environment, so its own Info is already the complete
-- first-class value the Apply protocol enters.
data LocalFunction = LocalFunction
 { localFunctionIdentity :: AstIdent
 , localFunctionArgs :: [AstBinder]
 , localFunctionSourceCaptures :: [AstIdent]
 , localFunctionCaptureMap :: [LocalFunctionCapture]
 , localFunctionPhysicalCaptures :: [AstIdent]
 , localFunctionPhysicalCaptureReps :: [LexicalCapture]
 , localFunctionBody :: AstExpr
 } deriving (Eq,Show)

-- | A static-known group at one lexical letrec.  Binding identity, rather
-- than spelling, selects a target; consumers retain the group's members when
-- resolving calls in nested closures.
data LocalFunctionPathStep
 = LocalFunctionClosureBody AstIdent
 | LocalFunctionLetBody
 | LocalFunctionCaseScrutinee
 | LocalFunctionCaseAlternative Int
 | LocalFunctionTickBody
 deriving (Eq,Show)

data LocalFunctionGroup = LocalFunctionGroup
 { localFunctionGroupPath :: [LocalFunctionPathStep]
 , localFunctionGroupMembers :: [LocalFunction]
 } deriving (Eq,Show)

-- | Explicit source-to-physical mapping for one closure free-list entry.  A
-- known function capture expands to its complete non-function environment.
data LocalFunctionCapture = LocalFunctionCapture
 { sourceCaptureIdentity :: AstIdent
 , physicalCaptureIdentities :: [AstIdent]
 } deriving (Eq,Show)

-- | A closed first-class function value: a nonrecursive bind of a fresh
-- lifted local to a reentrant closure with exactly one lifted formal, a
-- lifted result and no source captures. Only this exact shape may serve as
-- a value; capturing closures never become values, so no capture lifetime
-- or representation decision is hidden here.
closedFunctionValue :: AstBind -> Maybe LocalFunction
closedFunctionValue (AstBind binder AstClosure{closureUpdate=update,closureCcs=ccs,closureFree=[],closureArgs=[formal],closureBody=body,closureTypeReps=Just reps,closureDeadEnd=dead})
 | validLocal (binderIdent binder) && binderReps binder==lifted && binderExported binder==Nothing
 , update=="reentrant" && ccs=="current" && reps==lifted && dead/=Just True
 , validLocal (binderIdent formal) && binderReps formal==lifted
 = Just (LocalFunction (binderIdent binder) [formal] [] [] [] [] body)
closedFunctionValue _ = Nothing

-- | Closed function values bound by nonrecursive lets anywhere in the owner
-- body, paired with the closure-body path of their allocating bind. Paths
-- mirror the group-walk step convention so row labels stay unique and
-- stable. Bodies must name only their formal besides globals; anything else
-- refuses downstream in the closure-environment derivation, never here.
docClosedValueFunctions :: AstExpr -> [([LocalFunctionPathStep], LocalFunction)]
docClosedValueFunctions = go []
 where
  go path expr = case expr of
   AstLet False binds rest ->
     concatMap (bindValue path) binds ++ go (path++[LocalFunctionLetBody]) rest
   AstLet True binds rest ->
     concatMap (rhsValue path) binds ++ go (path++[LocalFunctionLetBody]) rest
   AstLetNoEscape _ binds rest ->
     concatMap (rhsValue path) binds ++ go (path++[LocalFunctionLetBody]) rest
   AstCase scrut _ _ alts ->
     go (path++[LocalFunctionCaseScrutinee]) scrut
       ++ concatMap (\(index, AstAlt _ _ branch) ->
            go (path++[LocalFunctionCaseAlternative index]) branch) (zip [0..] alts)
   AstTick _ body -> go (path++[LocalFunctionTickBody]) body
   _ -> []
  bindValue path bind@(AstBind binder rhs) = case rhs of
   AstClosure{closureBody=body} ->
     [(path++[LocalFunctionClosureBody (binderIdent binder)], fn)
     | Just fn <- [closedFunctionValue bind], closedValueWellScoped fn]
       ++ go (path++[LocalFunctionClosureBody (binderIdent binder)]) body
   _ -> []
  rhsValue path (AstBind binder AstClosure{closureBody=body}) =
    go (path++[LocalFunctionClosureBody (binderIdent binder)]) body
  rhsValue _ _ = []

-- | A closed value body may name only its formal besides globals.
closedValueWellScoped :: LocalFunction -> Bool
closedValueWellScoped fn =
  let formalIx = Set.fromList (map (show . binderIdent) (localFunctionArgs fn))
  in all (`Set.member` formalIx) (map show (filter validLocal (scopedLocalFree (localFunctionBody fn))))

-- | Runtime environment for one real closure allocated beneath a static
-- known-function scope.  The source list and physical vector stay distinct:
-- known function identities expand to their transitive data captures.
data LocalClosureEnvironment = LocalClosureEnvironment
 { localClosureIdentity :: AstIdent
 , localClosurePath :: [LocalFunctionPathStep]
 , localClosureSourceCaptures :: [AstIdent]
 , localClosureCaptureMap :: [LocalFunctionCapture]
 , localClosurePhysicalCaptures :: [AstIdent]
 , localClosureBody :: AstExpr
 } deriving (Eq,Show)

-- | Substitute direct-callee-only known function captures with their complete
-- typed data environments.  The caller supplies the source-visible local
-- inventory; missing values and duplicate source captures refuse.
lowerKnownCaptureList
 :: [LocalFunction] -> [(AstIdent,[AstRep])] -> [AstIdent]
 -> Either String ([LocalFunctionCapture],[AstIdent])
lowerKnownCaptureList functions visible source = do
 unless (allUniqueOn show source) (Left "closure repeats a source capture identity")
 -- See Note [B3 Native Plan Stm Perf]: one 'Map' per call replaces the
 -- per-identity function/scope scans; first-wins indexing preserves the
 -- exact 'lookup' row on all inputs.
 let fnIx = Map.fromListWith (++) [(show (localFunctionIdentity fn), [fn]) | fn <- functions]
     visibleIx = firstWinsIx visible
 mappings<-mapM (one fnIx visibleIx) source
 let physical=ordNubOn show (concatMap physicalCaptureIdentities mappings)
 validatePhysicalLayout visible physical
 pure (mappings,physical)
 where
  one fnIx visibleIx ident=case Map.lookup (show ident) fnIx of
   Just [fn]->do
    unless (all (\physicalIdent -> Map.lookup (show physicalIdent) visibleIx `elem` [Just word,Just lifted])
        (localFunctionPhysicalCaptures fn))
      (Left "known function transitive capture is missing from its allocating lexical scope")
    pure (LocalFunctionCapture ident (localFunctionPhysicalCaptures fn))
   Just _->Left "closure known function capture is ambiguous"
   Nothing->case Map.lookup (show ident) visibleIx of
    Just reps | validLocal ident && reps `elem` [word,lifted]->pure (LocalFunctionCapture ident [ident])
    _->Left "closure data capture is missing from its allocating lexical scope"

validatePhysicalLayout :: [(AstIdent,[AstRep])] -> [AstIdent] -> Either String ()
validatePhysicalLayout visible physical=do
 unless (allUniqueOn show physical) (Left "closure physical environment repeats an identity")
 -- See Note [B3 Native Plan Stm Perf]: one first-wins index plus one
 -- census pass replace the per-capture scope scans and triple walks.
 let visibleIx = firstWinsIx visible
 reps<-mapM (\ident->maybe (Left "physical closure capture is absent from its allocating scope") Right (Map.lookup (show ident) visibleIx)) physical
 let (ints, liftedCount, others) = foldr countRep (0 :: Int, 0 :: Int, 0 :: Int) reps
     countRep r (i, l, o)
       | r == word = (i + 1, l, o)
       | r == lifted = (i, l + 1, o)
       | otherwise = (i, l, o + 1)
 unless (others == 0 && ints <= 64 && liftedCount <= 64)
   (Left "closure physical capture layout exceeds an INT/REF bank")

-- | Find bounded recursive reentrant groups whose every use is a saturated
-- direct call or a statically-known capture by another closure.  The latter
-- is closure converted by replacing that identity with its typed physical
-- environment; using a function as an ordinary value refuses.
analyzeLocalFunctionGroups :: AstExpr -> Either String [LocalFunctionGroup]
analyzeLocalFunctionGroups = analyzeLocalFunctionGroupsIn []

-- | Group analysis with an explicit allocating lexical scope. The outer
-- lexical walk supplies its live captures so functions closing over
-- outer thunk locals validate against the scope that allocates them.
analyzeLocalFunctionGroupsIn :: [(AstIdent,[AstRep])] -> AstExpr -> Either String [LocalFunctionGroup]
analyzeLocalFunctionGroupsIn initialVisible expression = do
 let normalized=normalizeJoins expression
 checkUses [] initialVisible normalized
 (groups,_) <- walk [] [] initialVisible normalized
 unless (length groups<=256) (Left "local function group inventory exceeds bounds")
 pure groups
 where
  -- Scope rows are known function declarations in lexical order.  The full
  -- free-variable closure is computed from the source closure lists below.
  walk path known visible expr = case expr of
   AstLet True binds rest -> do
    group <- localGroup path known visible binds
    let own=localFunctionGroupMembers group
        scope=known++own
    checkUses scope (visible++[(binderIdent b,binderReps b) | AstBind b _<-binds]) rest
    nestedRows <- mapM (\fn -> do
      let fnVisible=visible++[(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
          fnVisible'=fnVisible++[(i,reps) | i<-localFunctionPhysicalCaptures fn,Just reps<-[lookup i visible]]
      walk (path++[LocalFunctionClosureBody (localFunctionIdentity fn)]) scope fnVisible' (localFunctionBody fn)) own
    (tailGroups,_) <- walk (path++[LocalFunctionLetBody]) scope (visible++[(binderIdent b,binderReps b) | AstBind b _<-binds]) rest
    pure (group:concatMap fst nestedRows++tailGroups,known)
   AstLet False binds rest -> do
    rhsGroups <- fmap concat (mapM (\(AstBind b rhsExpr) -> walkRhs
      (path++[LocalFunctionClosureBody (binderIdent b)]) known visible rhsExpr) binds)
    mapM_ (checkBindingUse known visible) binds
    checkUses known (visible++[(binderIdent b,binderReps b) | AstBind b _<-binds]) rest
    (tailGroups,_) <- walk (path++[LocalFunctionLetBody]) known (visible++[(binderIdent b,binderReps b) | AstBind b _<-binds]) rest
    pure (rhsGroups++tailGroups,known)
   AstLetNoEscape _ _ _ -> Left "local function analysis does not admit let-no-escape"
   AstCase scrut binder _ alts -> do
    (scrutGroups,_) <- walk (path++[LocalFunctionCaseScrutinee]) known visible scrut
    branchRows <- mapM (\(index,AstAlt _ fields body) ->
      walk (path++[LocalFunctionCaseAlternative index]) known (visible++[(binderIdent b,binderReps b) | b<-binder:fields]) body) (zip [0..] alts)
    pure (scrutGroups++concatMap fst branchRows,known)
   AstTick _ body -> walk (path++[LocalFunctionTickBody]) known visible body
   _ -> pure ([],known)

  -- Nested inventory sees the closure's own formals, exactly like the
  -- use checker and the closure-environment walk do. Without them a
  -- formal used by an inner let looks unavailable even though the
  -- allocating scope provides it.
  walkRhs path known visible AstClosure{closureArgs=args,closureBody=body} = do
   (groups,_) <- walk path known (visible++[(binderIdent a,binderReps a) | a<-args]) body
   pure groups
  walkRhs _ _ _ _ = pure []

  localGroup path known visible binds = do
   unless (not (null binds) && length binds<=64)
     (Left "recursive local function group is empty or exceeds bounds")
   declared <- mapM localCandidate binds
   let ids=map localFunctionIdentity (known++declared)
       sourceScope=known++declared
   unless (allUniqueOn show ids && all distinctArgs declared)
     (Left "recursive local function identities/formals are duplicated")
   converted <- mapM (convertFunction sourceScope ids visible) declared
   let scope=known++converted
   -- Validate exact body uses only after each target's physical capture
   -- order is known.  Function code sees captures/formals, never allocator
   -- locals that its source environment did not retain.
   mapM_ (validateFunction scope ids visible) converted
   pure (LocalFunctionGroup path converted)

  localCandidate (AstBind binder closure@AstClosure{}) = do
   let ident=binderIdent binder
   -- Join points satisfy the same saturated-entry discipline the group
   -- protocol needs: a join is always entered directly, never shared
   -- through Apply frames, so normalized join groups validate exactly
   -- like recursive functions. See Note [General lexical function owners].
   unless (validLocal ident && binderReps binder==lifted && binderExported binder==Nothing
     && closureUpdate closure `elem` ["reentrant","jumped-to"] && not (null (closureArgs closure))
     && length (closureArgs closure)<=64
     && closureDeadEnd closure/=Just True && closureTypeReps closure==Just lifted
     && all validFormal (closureArgs closure))
     (Left "recursive local function is not a fresh lifted reentrant closure")
   unless (allUniqueOn show (closureFree closure))
     (Left "recursive local function repeats a source capture")
   pure (LocalFunction ident (closureArgs closure) (closureFree closure) [] [] [] (closureBody closure))
  localCandidate _=Left "recursive group contains a non-function binding"

  validateFunction scope ids visible fn = do
   -- See Note [B3 Native Plan Stm Perf]: one index per call replaces
   -- the per-capture scope scans; group scopes are validated unique
   -- before use, so 'Set' membership is exact here.
   let visibleIx=firstWinsIx visible
       args=map binderIdent (localFunctionArgs fn)
       physicalVisible=[(i,reps) | i<-localFunctionPhysicalCaptures fn,Just reps<-[Map.lookup (show i) visibleIx]]
       functionVisible=[(localFunctionIdentity target,lifted) | target<-scope]
       fnVisible=functionVisible++physicalVisible++[(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
       knownIx=Set.fromList (map (show . localFunctionIdentity) scope)
       argsIx=Set.fromList (map show args)
       idsIx=Set.fromList (map show ids)
   unless (all (capturedInScope knownIx argsIx idsIx visibleIx) (localFunctionSourceCaptures fn))
     (Left "recursive local function capture is outside lexical scope")
   let needed=filter validLocal (scopedLocalFree (localFunctionBody fn))
       availableIx=Set.fromList (map show (args++localFunctionSourceCaptures fn))
   unless (all (`Set.member` availableIx) (map show needed))
     (Left "recursive local function body has an uncaptured local dependency")
   checkUses scope fnVisible (localFunctionBody fn)
  convertFunction scope ids visible fn = do
   -- See Note [B3 Native Plan Stm Perf]: one first-wins index per call
   -- plus first-occurrence dedup replace the per-capture scope scans
   -- and quadratic 'stableNub'.
   let visibleIx=firstWinsIx visible
       idsIx=Set.fromList (map show ids)
       src=localFunctionSourceCaptures fn
   mapping <- mapM (expandCapture scope idsIx visibleIx []) src
   let physical=ordNubOn show (concatMap snd mapping)
   validatePhysicalLayout visible physical
   unless (length (localFunctionArgs fn)+length [i | i<-physical,Map.lookup (show i) visibleIx==Just lifted]<=64)
     (Left "recursive function incoming REF bank exceeds capacity")
   physicalReps<-mapM (\ident->case Map.lookup (show ident) visibleIx of
     Just reps | reps `elem` [word,lifted]->Right (LexicalCapture ident reps)
     _->Left "recursive function physical capture has no source representation") physical
   pure fn{localFunctionCaptureMap=[LocalFunctionCapture i env | (i,env)<-mapping]
          ,localFunctionPhysicalCaptures=physical
          ,localFunctionPhysicalCaptureReps=physicalReps}

  expandCapture scope idsIx visibleIx visiting ident
   | Set.member (show ident) idsIx =
      if ident `elem` visiting then pure (ident,[]) else do
       fn <- uniqueFunction scope ident
       -- A function edge contributes its transitive data environment.  The
       -- visited set closes self/mutual-recursive SCCs without emitting code
       -- identities into the physical REF bank.
       let direct=localFunctionSourceCaptures fn
           -- Formals extend only absent keys: the allocating scope keeps
           -- first-row priority exactly like the 'lookup' chain it replaces.
           fnVisibleIx=foldr (\(i,r) m -> Map.insertWith (flip const) (show i) r m) visibleIx
             [(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
       expanded <- mapM (expandCapture scope idsIx fnVisibleIx (ident:visiting)) direct
       pure (ident,ordNubOn show (concatMap snd expanded))
   | otherwise = do
      unless (validLocal ident && Map.member (show ident) visibleIx)
        (Left "recursive function data capture is not a visible local binding")
      reps<-maybe (Left "recursive function data capture has no source representation") Right (Map.lookup (show ident) visibleIx)
      unless (reps `elem` [word,lifted]) (Left "recursive function capture representation is outside INT/REF")
      pure (ident,[ident])

  checkUses scope visible expr = case expr of
   AstApp fun args -> do
    case lookupFunction scope fun of
     Just target -> unless (length args==length (localFunctionArgs target))
       (Left "known local function use is not saturated")
     Nothing -> pure ()
    mapM_ (checkValueUse scope visible) args
   AstCon _ args _ -> mapM_ (checkValueUse scope visible) args
   AstOp _ args _ _ -> mapM_ (checkValueUse scope visible) args
   AstCase scrut binder _ alts -> do
    checkUses scope visible scrut
    mapM_ (\(AstAlt _ fields body) -> checkUses scope
      (visible++[(binderIdent b,binderReps b) | b<-binder:fields]) body) alts
   AstLet True binds rest -> do
    group<-localGroup [] scope visible binds
    let nested=localFunctionGroupMembers group
        nestedScope=scope++nested
        nestedVisible=visible++[(localFunctionIdentity fn,lifted) | fn<-nested]
    mapM_ (\fn -> do
      let functionVisible=[(localFunctionIdentity target,lifted) | target<-nestedScope]
          fnVisible=functionVisible
            ++[(i,reps) | i<-localFunctionPhysicalCaptures fn,Just reps<-[lookup i visible]]
            ++[(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
      checkUses nestedScope fnVisible (localFunctionBody fn)) nested
    checkUses nestedScope nestedVisible rest
   AstLet False binds rest -> do
    mapM_ (checkBindingUse scope visible) binds
    let binders=[(binderIdent b,binderReps b) | AstBind b _<-binds]
    checkUses scope (visible++binders) rest
   AstLetNoEscape _ _ _ -> Left "let-no-escape is outside local function use analysis"
   AstTick _ body -> checkUses scope visible body
   _ -> pure ()
  checkBindingUse scope visible (AstBind _ AstClosure{closureFree=captures,closureArgs=args,closureBody=body}) = do
   -- Function identities in a closure free list are legal only because the
   -- body is separately proven to use them as saturated direct callees.
   -- See Note [B3 Native Plan Stm Perf]: per-closure 'Set'/'Map' indexes
   -- replace the repeated membership scans; group scopes are validated
   -- unique before use, so 'Set' membership is exact here.
   let scopeIx=Set.fromList (map (show . localFunctionIdentity) scope)
       sourceIx=Set.fromList (map show captures)
       visibleIx=firstWinsIx visible
   mapM_ (\i -> unless (Set.member (show i) scopeIx || validLocal i) (Left "closure free identity is invalid")) captures
   (_,physical)<-lowerKnownCaptureList scope visible captures
   let knownCallees=filter ((`Set.member` scopeIx) . show) (scopedLocalFree body)
   unless (all (`Set.member` sourceIx) (map show knownCallees))
     (Left "known local call target is absent from the closure source free list")
   let needed=filter (\i->validLocal i && Set.notMember (show i) scopeIx) (scopedLocalFree body)
       availableIx=Set.fromList (map show (physical++map binderIdent args))
   unless (all (`Set.member` availableIx) (map show needed))
     (Left "closure body has a local dependency absent from its source free list")
   let functionVisible=[(localFunctionIdentity fn,lifted) | fn<-scope]
       bodyVisible = functionVisible++[(i,reps) | i<-physical,Just reps<-[Map.lookup (show i) visibleIx]]
         ++[(binderIdent a,binderReps a) | a<-args]
   checkUses scope bodyVisible body
  checkBindingUse scope visible (AstBind _ (AstConRhs _ _ args _)) = mapM_ (checkValueUse scope visible) args
  checkValueUse scope visible (AstVar ident)
   | isKnown scope ident = Left "local function escapes through an argument, constructor or operation"
   | validLocal ident && lookup ident visible==Nothing = Left "local value is unavailable at its source use"
   | otherwise = Right ()
  checkValueUse _ _ (AstLitArg _) = Right ()

  capturedInScope knownIx argsIx idsIx visibleIx ident = validLocal ident
   && Set.notMember (show ident) argsIx
   && (Map.member (show ident) visibleIx || Set.member (show ident) idsIx || Set.member (show ident) knownIx)
  isKnown scope ident = lookupFunction scope ident/=Nothing
  lookupFunction scope ident = case [fn | fn<-scope,localFunctionIdentity fn==ident] of
   [fn]->Just fn
   _->Nothing
  uniqueFunction scope ident = maybe (Left "known local function target is ambiguous") Right (lookupFunction scope ident)
  distinctArgs fn = let args=map binderIdent (localFunctionArgs fn) in allUniqueOn show args
  validFormal binder = validLocal (binderIdent binder) && binderReps binder==lifted

-- | Syntactic group presence: any recursive let in the owner body routes
-- away from the lexical family. This never fails, so routing cannot
-- regress on documents the closure analysis does not cover.
ownerHasStaticGroups :: AstDoc -> LM.Identity -> Bool
ownerHasStaticGroups doc owner=case
 [body | AstBindGroup _ bindings<-astItems doc
       ,AstBind binder AstClosure{closureBody=body}<-bindings
       ,sameOwner (binderIdent binder) owner] of
  [one]->containsRec one
  _->False
 where
  sameOwner ident ownerKey=identEntity ident==BindingEntity && identNamespace ident==LM.identNs ownerKey
   && identUnit ident==Just (LM.identUnit ownerKey) && identModule ident==Just (LM.identModule ownerKey)
   && identName ident==LM.identName ownerKey && fmap fromInteger (identOrdinal ident)==LM.identOrd ownerKey
   && identParent ident==LM.identParent ownerKey
  containsRec expression=case expression of
   AstLet True _ _->True
   AstLet False binds rest->any (containsRhs . (\(AstBind _ rhs)->rhs)) binds || containsRec rest
   AstLetNoEscape _ binds rest->any (containsRhs . (\(AstBind _ rhs)->rhs)) binds || containsRec rest
   AstCase scrut _ _ alts->containsRec scrut || any (containsRec . (\(AstAlt _ _ body)->body)) alts
   AstTick _ body->containsRec body
   _->False
  containsRhs (AstClosure _ _ _ _ body _ _)=containsRec body
  containsRhs _=False

-- | Top-level local-function groups for one public owner body. Lexical
-- routing uses the inventory without re-deriving labels or methods.
docLocalFunctionGroups :: AstDoc -> LM.Identity -> Either String [LocalFunctionGroup]
docLocalFunctionGroups doc owner=case
 [body | AstBindGroup _ bindings<-astItems doc
       ,AstBind binder AstClosure{closureBody=body}<-bindings
       ,sameOwner (binderIdent binder) owner] of
  [one]->fst <$> deriveLocalClosureEnvironments one
  _->Left "local-function owner body is missing or ambiguous"
 where
  sameOwner ident ownerKey=identEntity ident==BindingEntity && identNamespace ident==LM.identNs ownerKey
   && identUnit ident==Just (LM.identUnit ownerKey) && identModule ident==Just (LM.identModule ownerKey)
   && identName ident==LM.identName ownerKey && fmap fromInteger (identOrdinal ident)==LM.identOrd ownerKey
   && identParent ident==LM.identParent ownerKey

-- | Re-derive every actual closure environment under the function groups.
-- All extra physical captures must already be available at the source
-- allocation site, and every local body dependency must be accounted for.
deriveLocalClosureEnvironments
 :: AstExpr -> Either String ([LocalFunctionGroup],[LocalClosureEnvironment])
deriveLocalClosureEnvironments expression=do
 let normalized=normalizeJoins expression
 groups<-analyzeLocalFunctionGroups normalized
 closures<-walk groups [] [] [] normalized
 pure (groups,closures)
 where
  walk groups known visible path expr=case expr of
   AstLet True binds rest->do
    group<-case [g | g<-groups,localFunctionGroupPath g==path] of
      [one]->Right one
      _->Left "recursive function source path has no unique planned group"
    let members=localFunctionGroupMembers group
        scope=known++members
        functionVisible=[(localFunctionIdentity fn,lifted) | fn<-scope]
        fnVisible=visible++[(localFunctionIdentity fn,lifted) | fn<-members]
    nested<-fmap concat (mapM (\fn->do
      let args=[(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
          saved=[(i,reps) | i<-localFunctionPhysicalCaptures fn,Just reps<-[lookup i visible]]
      walk groups scope (functionVisible++args++saved)
        (path++[LocalFunctionClosureBody (localFunctionIdentity fn)]) (localFunctionBody fn)) members)
    tailClosures<-walk groups scope (fnVisible++[(binderIdent b,binderReps b) | AstBind b _<-binds])
      (path++[LocalFunctionLetBody]) rest
    pure (nested++tailClosures)
   AstLet False binds rest->do
    rhsClosures<-fmap concat (mapM (\(AstBind binder rhsExpr)->case rhsExpr of
      AstClosure{closureFree=source,closureArgs=args,closureBody=body}->do
       (mapping,physical)<-lowerKnownCaptureList known visible source
       -- See Note [B3 Native Plan Stm Perf]: per-closure 'Set'/'Map'
       -- indexes replace the repeated membership scans below.
       let knownIx=Set.fromList (map (show . localFunctionIdentity) known)
           sourceIx=Set.fromList (map show source)
           visibleIx=firstWinsIx visible
           needed=filter (\i->validLocal i && Set.notMember (show i) knownIx) (scopedLocalFree body)
           availableIx=Set.fromList (map show (physical++map binderIdent args))
       unless (all (`Set.member` availableIx) (map show needed))
         (Left "allocated closure body has a dependency absent from its source free list")
       let knownCallees=filter ((`Set.member` knownIx) . show) (scopedLocalFree body)
       unless (all (`Set.member` sourceIx) (map show knownCallees))
         (Left "known local call target is absent from the closure source free list")
       let functionVisible=[(localFunctionIdentity fn,lifted) | fn<-known]
           bodyVisible = functionVisible++[(i,reps) | i<-physical,Just reps<-[Map.lookup (show i) visibleIx]]
             ++[(binderIdent a,binderReps a) | a<-args]
       inner<-walk groups known bodyVisible
         (path++[LocalFunctionClosureBody (binderIdent binder)]) body
       pure (LocalClosureEnvironment (binderIdent binder)
         (path++[LocalFunctionClosureBody (binderIdent binder)]) source mapping physical body:inner)
      _->pure []) binds)
    tailClosures<-walk groups known (visible++[(binderIdent b,binderReps b) | AstBind b _<-binds])
      (path++[LocalFunctionLetBody]) rest
    pure (rhsClosures++tailClosures)
   AstLetNoEscape _ _ _->Left "local closure environment analysis does not admit let-no-escape"
   AstCase scrut binder _ alts->do
    scrutClosures<-walk groups known visible (path++[LocalFunctionCaseScrutinee]) scrut
    branches<-fmap concat (mapM (\(index,AstAlt _ fields body)->
      walk groups known (visible++[(binderIdent b,binderReps b) | b<-binder:fields])
        (path++[LocalFunctionCaseAlternative index]) body) (zip [0..] alts))
    pure (scrutClosures++branches)
   AstTick _ body->walk groups known visible (path++[LocalFunctionTickBody]) body
   _->pure []

-- Note [General lexical function owners]
--
-- The closed-CAF owner gate below is the historical admission: a nullary
-- updatable CAF whose body is walked with an empty scope. Commit 2 admits
-- reentrant function owners generally (zero benchmark-name special-casing,
-- INV-QUAL-006): a closed reentrant closure with lifted or word formals
-- seeds the walk scope with its formals, and the declared result spell
-- drives the tail expectation. Addresses, void, sub-word and multi-spell
-- formals or results refuse loudly. Join points normalize to lets before
-- analysis (see
-- 'normalizeJoins'): a non-recursive join group is an ordinary
-- non-recursive let, and a recursive join group is an ordinary recursive
-- group, so the group discipline below covers both without a join
-- special case. Recursive top-level owners stay excluded: recursion is
-- a group property of the body, never of the module inventory.
-- See Note [General lexical function owners] in ModuleLexicalThunkMethods,
-- ModuleLexicalInfo, ModuleProduce and ModuleRequest.
analyzeLexicalThunkPlan :: AstDoc -> LM.Identity -> Either String LexicalPlan
analyzeLexicalThunkPlan doc owner=do
 unless (LM.identEntity owner=="binding" && LM.identNs owner=="v"
   && LM.identUnit owner==astUnit doc && LM.identModule owner==astModule doc)
   (Left "lexical thunk owner is outside the source module")
 (binder,rhs)<-case [(length binds,b,r) | AstBindGroup False binds<-astItems doc
            ,AstBind b r<-binds,key (binderIdent b)==Just owner] of
   [(1,b,r)]->Right (b,r)
   _->Left "lexical thunk owner is missing, ambiguous, recursive or not lifted"
 (formals,body,expected)<-case rhs of
   AstClosure "updatable" "caf" [] [] e (Just reps) dead
     | reps==lifted && binderReps binder==lifted && dead/=Just True->Right ([],e,lifted)
   AstClosure "reentrant" _ [] args e (Just reps) dead
     | binderReps binder==reps && dead/=Just True && reps `elem` [lifted,word,[AstRep "addr"]]
     , all formalOk args, distinctFormals args->Right (map capture args,e,reps)
   _->Left "lexical thunk owner is not a closed updatable lifted CAF or a closed reentrant function"
 factsD0<-walk Nothing [] formals (scopeIxFrom formals) [] expected (normalizeJoins body)
 let (thunks,cases,literals)=factsD0 ([],[],[])
 unless (not (null thunks) && length thunks<=256 && length cases<=256
     && allUniqueOn show (map thunkLocal thunks)
     && allUniqueOn show (map thunkPath thunks))
   (Left "lexical thunk inventory is empty, duplicated or outside bounds")
 pure (LexicalPlan owner thunks cases literals)
 where
 -- See Note [B3 Native Plan Stm Perf]: the walk threads 'Facts' as a
 -- difference list ('(.)' instead of 'append', 'id' instead of
 -- 'empty'), probes scope through 'scopeIx' instead of repeated
 -- linear scans, and fuses the bank census into one pass.
 walk entry path scope scopeIx static expected expression=case expression of
   AstLet False [AstBind b r] rest->do
     unless (validLocal (binderIdent b) && binderReps b==lifted
       && binderExported b==Nothing && Map.notMember (show (binderIdent b)) scopeIx)
       (Left "lexical let binder is not one fresh lifted local")
     nested<-case r of
       -- Updatable, single-entry and nullary join-point thunks share one
       -- allocation model: a join entered at most once needs no update
       -- frame, and treating it as updatable stays denotationally sound.
       -- See Note [General lexical function owners].
       AstClosure update "current" captures [] body (Just reps) dead
         | update `elem` ["updatable","single-entry","jumped-to"]
         , reps==lifted && dead/=Just True->do
           unless (allUniqueOn show captures) (Left "local thunk repeats a capture")
           captured<-mapM (lookupLocalIx scopeIx) captures
           let (capturedInts,capturedLifted,capturedOthers)=censusBanks captured
           unless (capturedOthers==0 && capturedInts<=64 && capturedLifted<=64)
             (Left "local thunk capture layout is outside INT/REF banks")
           facts<-walk (Just (binderIdent b)) (path++[0]) captured (scopeIxFrom captured) static lifted body
           pure (factsD ([LexicalThunk (binderIdent b) path captured body],[],[]) . facts)
       AstConRhs "current" con args ticks | ticks==Nothing || ticks==Just []->do
         constructor scopeIx con args
         pure id
       -- A closed first-class function value binds no row: its member entry
       -- method covers the body through the anchored member rows, while the
       -- surrounding chain keeps only the lifted value slot. The tail may
       -- pass the value to another call or invoke it saturated; both stay
       -- inside the Apply protocol because the physical environment is empty.
       AstClosure{} | Just fn<-closedFunctionValue (AstBind b r)->do
        let formalIx=Set.fromList (map show (map binderIdent (localFunctionArgs fn)))
            needed=filter validLocal (scopedLocalFree (localFunctionBody fn))
        unless (all (`Set.member` formalIx) (map show needed))
          (Left "closed function value body has a nonlocal dependency")
        pure id
       _->Left "lexical let is not an ordinary updatable thunk or current constructor"
     let valueStatic=case closedFunctionValue (AstBind b r) of
           Just fn->[(localFunctionIdentity fn,length (localFunctionArgs fn))]
           Nothing->[]
         scopeTail=scope++[LexicalCapture (binderIdent b) lifted]
     tailFacts<-walk entry (path++[1]) scopeTail (scopeIxExtend [LexicalCapture (binderIdent b) lifted] scopeIx) (static++valueStatic) expected rest
     pure (nested . tailFacts)
   -- Static local-function groups are opaque to the lexical row walk:
   -- the group analysis validates every nested body and the tail uses,
   -- while lexical rows cover only the surrounding thunk chain. The
   -- tail continues with the group members as saturated-only callees.
   AstLet True binds rest->do
     groups<-analyzeLocalFunctionGroupsIn
       [(captureIdentity c,captureReps c) | c<-scope] (AstLet True binds rest)
     let top=[fn | group<-groups,null (localFunctionGroupPath group)
                 ,fn<-localFunctionGroupMembers group]
         static'=static++[(localFunctionIdentity fn,length (localFunctionArgs fn)) | fn<-top]
     walk entry (path++[1]) scope scopeIx static' expected rest
   -- Multi-way data dispatch over a suspended application (two or more
   -- data alternatives with an optional trailing DEFAULT): the entry
   -- evaluates the call, pushes one resume row, and the resume method
   -- dispatches on the delivered tag. Each alternative binds its own
   -- fields; continuation liveness spans every branch. See Note
   -- [General lexical function owners].
   AstCase scrut b typ alts@(_:_:_) | AlgAlt _<-typ->do
     unless (validLocal (binderIdent b) && Map.notMember (show (binderIdent b)) scopeIx
       && binderReps b==lifted)
       (Left "lexical multi-way case binder is not a fresh lifted local")
     datas<-multiDataAlts alts
     unless (case scrut of AstApp{}->True; _->False)
       (Left "lexical multi-way case scrutinee is not a suspended application")
     scrutFacts<-walk entry (path++[0]) scope scopeIx static lifted scrut
     branched<-mapM (\(n,AstAlt _ fields branch)->do
       let fieldIx=Set.fromList (map (show . binderIdent) fields)
       unless (all (validLocal . binderIdent) fields
         && allUniqueOn show (map binderIdent fields)
         && all ((`Map.notMember` scopeIx) . show . binderIdent) fields
         && Set.notMember (show (binderIdent b)) fieldIx)
         (Left "lexical multi-way alternative binders are not fresh source locals")
       walk entry (path++[1,n]) (scope++map capture (b:fields))
         (scopeIxExtend (map capture (b:fields)) scopeIx) static expected branch) (zip [0..] datas)
     -- See Note [B3 Native Plan Stm Perf]: one 'Set' plus one census
     -- pass replace the nubbed membership scan and triple walks.
     let keepIx=Set.fromList (map show (concatMap (free . altBranch) datas))
         saved=[c | c<-scope,Set.member (show (captureIdentity c)) keepIx]
         (savedInts,savedLifted,savedOthers)=censusBanks saved
     unless (savedOthers==0 && savedInts<=64 && savedLifted<=64)
       (Left "lexical multi-way continuation needs unsupported saved representation")
     pure (foldr (.) scrutFacts (factsD ([],[LexicalCase entry path lifted saved],[]):branched))
   AstCase scrut b typ [AstAlt con fields branch]->do
     unless (validLocal (binderIdent b) && Map.notMember (show (binderIdent b)) scopeIx
       && all (validLocal . binderIdent) fields
       && allUniqueOn show (binderIdent b:map binderIdent fields)
       && all ((`Map.notMember` scopeIx) . show . binderIdent) fields)
       (Left "lexical case binder/fields are not fresh source locals")
     (incoming,suspends)<-case (typ,con,fields,scrut) of
       (AlgAlt tc,DataAlt dc,[field],AstApp{}) | canonical TyconEntity "Int" tc
         && canonical ConstructorEntity "I#" dc && binderReps field==word->do
           reps<-constructorLayout dc
           unless (reps==word && [(parent,tag) | AstConstructor i parent tag _ _<-astConstructors doc,i==dc]==[(tc,1)]
             && [tags | AstTycon t tags<-astTycons doc,t==tc]==[[(dc,1)]])
             (Left "boxed Int case lacks its exact I#/Int field/tag proof")
           pure (lifted,True)
       -- General single-constructor unpacking without a tag check: the
       -- tycon proves a unique (constructor, tag), so dispatch is dead
       -- code. This mirrors the case lane's single-data-alt precedent
       -- (Commit 1) and covers pairs, lists and Maybe under one rule.
       -- See Note [General lexical function owners].
       (AlgAlt tc,DataAlt dc,_,AstApp{}) | singleCon (astTycons doc) tc dc->pure (lifted,True)
       -- Unboxing through an unboxed primop scrutinee evaluates inline
       -- with no suspension: the operation result is the dispatched
       -- value, and the single-constructor proof rules out a tag check.
       (AlgAlt tc,DataAlt dc,_,AstOp{}) | singleCon (astTycons doc) tc dc->pure (lifted,False)
       -- A lone DEFAULT on a lifted application suspends for the effect
       -- and resumes straight into the branch: no tag exists to dispatch.
       (AlgAlt _,DefaultAlt,[],AstApp{})->pure (lifted,True)
       (PrimAlt rep,DefaultAlt,[],AstOp{}) | [rep]==word->pure (word,False)
       (PrimAlt (AstRep "addr"),DefaultAlt,[],AstLit StringLiteral{})->pure ([AstRep "addr"],False)
       _->Left "lexical case is outside N-way data, unboxing and single-way alternatives"
     unless (binderReps b==incoming) (Left "lexical case binder representation disagrees")
     scrutFacts<-walk entry (path++[0]) scope scopeIx static incoming scrut
     -- See Note [B3 Native Plan Stm Perf]: one 'Set' plus one census
     -- pass replace the membership scan and triple walks.
     let keepIx=Set.fromList (map show (free branch))
         saved=[c | c<-scope,Set.member (show (captureIdentity c)) keepIx]
         (savedInts,savedLifted,savedOthers)=censusBanks saved
     unless (savedOthers==0 && savedInts<=64 && savedLifted<=64)
       (Left "lexical continuation needs unsupported saved representation")
     branchFacts<-walk entry (path++[1]) (scope++map capture (b:fields))
       (scopeIxExtend (map capture (b:fields)) scopeIx) static expected branch
     pure ((if suspends then factsD ([],[LexicalCase entry path incoming saved],[]) else id)
       . scrutFacts . branchFacts)
   AstApp fun args->case lookup fun static of
     Just arity->do
       unless (length args==arity) (Left "known local function use is not saturated")
       actuals<-mapM (argReps scopeIx) args
       unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
         (Left "lexical call has an unsupported actual representation")
       pure id
     Nothing->do
       funRep<-valueReps scopeIx fun
       unless (funRep==lifted && expected==lifted) (Left "lexical value call is not a lifted result")
       actuals<-mapM (argReps scopeIx) args
       unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
         (Left "lexical call has an unsupported actual representation")
       pure id
   AstOp (PrimOp op) args reps Nothing->do
     (arity,result)<-maybe (Left ("lexical primitive is outside the total machine-word family: "++op))
       Right (lexicalPrimop op)
     unless (length args==arity && reps==result && result==word && expected==word)
       (Left "lexical primitive arity/result disagrees with source")
     actuals<-mapM (argReps scopeIx) args
     unless (all (==word) actuals) (Left "lexical primitive has a non-INT operand")
     pure id
   AstCon con args _->do
     constructor scopeIx con args
     unless (expected==lifted) (Left "lexical constructor tail must deliver a lifted value")
     pure id
   AstLit (StringLiteral bytes) | expected==[AstRep "addr"]->
     pure (factsD ([],[],[LexicalLiteral entry path bytes]))
   _->Left "lexical thunk body has unsupported control/value flow"

 argReps scopeIx (AstVar v)=valueReps scopeIx v
 argReps _ (AstLitArg literal@(NumberLiteral "int" _))=do
   _<-staticWordLiteral literal
   pure word
 argReps _ _=Left "lexical literal actual is outside source INT"
 valueReps scopeIx ident
   | validLocal ident=captureReps <$> lookupLocalIx scopeIx ident
   | otherwise=do
       full<-maybe (Left "lexical global value lacks a full identity") Right (key ident)
       let externals=[(reps,dead) | AstExternal i _ _ _ reps dead<-astExternals doc,i==ident]
       if LM.identUnit full==astUnit doc && LM.identModule full==astModule doc
         then case ([binderReps b | AstBindGroup _ bs<-astItems doc,AstBind b _<-bs,binderIdent b==ident]
               ++[binderReps b | AstString b _<-astItems doc,binderIdent b==ident],externals) of
           ([r],[])->Right r
           _->Left "lexical owned value is missing or has conflicting declarations"
         else case externals of
           [(Just r,dead)] | dead/=Just True->Right r
           _->Left "lexical external value has no unique typed nondead declaration"
 constructor scopeIx ident args=do
   reps<-constructorLayout ident
   actuals<-mapM (argReps scopeIx) args
   unless (actuals==map (:[]) reps) (Left "lexical constructor fields disagree with source operand representations")
 constructorLayout ident=do
   (tc,tag,reps)<-case [(tc,tag,arity,layout) | AstConstructor i tc tag arity layout<-astConstructors doc,i==ident] of
     [(tc,tag,arity,FieldReps reps)] | arity==toInteger (length reps) && tag>0 && tag<=2147483647->Right (tc,tag,reps)
     _->Left "lexical constructor lacks one exact source field layout"
   unless ([tags | AstTycon t tags<-astTycons doc,t==tc] /= []
     && case [tags | AstTycon t tags<-astTycons doc,t==tc] of
       [tags]->length [() | (c,n)<-tags,c==ident,n==tag]==1
       _->False) (Left "lexical constructor parent/tag is ambiguous")
   unless (length (filter (==AstRep "int") reps)<=64 && length (filter (==AstRep "lifted") reps)<=64
     && all ((`elem` ["int","lifted"]) . repSpelling) reps)
     (Left "lexical constructor has unsupported field representation")
   pure reps

-- | A tycon with exactly one constructor admits tag-free unpacking:
-- the single alternative cannot mismatch a well-formed scrutinee.
-- See Note [General lexical function owners].
singleCon :: [AstTycon] -> AstIdent -> AstIdent -> Bool
singleCon tycons tc dc=case [tags | AstTycon t tags<-tycons,t==tc] of
 [[(c,_)]]->c==dc
 _->False
-- | Validate a multi-way alternative list: one or more distinct data
-- constructors with an optional trailing binder-free DEFAULT. The full
-- list is returned unchanged; anything else refuses.
multiDataAlts :: [AstAlt] -> Either String [AstAlt]
multiDataAlts alts=case reverse alts of
 (AstAlt DefaultAlt [] _:rest) | not (null rest)->check (reverse rest)
 _->check alts
 where
 check datas
  | not (null datas) && all isData datas && distinctCons datas=Right alts
  | otherwise=Left "lexical multi-way alternatives are not distinct data constructors with an optional trailing DEFAULT"
 isData (AstAlt (DataAlt _) _ _)=True
 isData _=False
 distinctCons xs=allUniqueOn show (map conOf xs)
 conOf (AstAlt (DataAlt c) _ _)=Just c
 conOf _=Nothing
altBranch :: AstAlt -> AstExpr
altBranch (AstAlt _ _ branch)=branch
-- | The total machine-word primop family: bitwise and/or/xor (binary) and
-- complement (unary), each word in and word out. @wordOp@ in
-- ModuleLexicalThunkMethods lowers exactly this family; the two tables must
-- stay identical. See Note [General lexical function owners].
lexicalPrimop :: String -> Maybe (Int, [AstRep])
lexicalPrimop op=case op of
 "andI#"->Just (2,word)
 "orI#"->Just (2,word)
 "xorI#"->Just (2,word)
 "notI#"->Just (1,word)
 _->Nothing
capture :: AstBinder -> LexicalCapture
capture b=LexicalCapture (binderIdent b) (binderReps b)
formalOk :: AstBinder -> Bool
formalOk a=validLocal (binderIdent a) && binderReps a `elem` [lifted,word]
distinctFormals :: [AstBinder] -> Bool
distinctFormals args=allUniqueOn show (map binderIdent args)
normalizeJoins :: AstExpr -> AstExpr
normalizeJoins expression=case expression of
 AstLetNoEscape rec binds rest->AstLet rec (map normalizeBind binds) (normalizeJoins rest)
 -- A singleton non-recursive function binding joins the recursive group
 -- discipline: the group analysis validates saturated uses and the
 -- member machinery emits the entry, and well-formed non-recursive
 -- input has no self reference for the rec scope to wrongly admit.
 -- Multi-bind groups keep their shape and refuse downstream, so source
 -- paths are identical with and without normalization.
 AstLet False [single@(AstBind _ (AstClosure _ _ _ (_:_) _ _ _))] rest
   | closedFunctionValue single==Nothing->
   AstLet True [normalizeBind single] (normalizeJoins rest)
 AstLet rec binds rest->AstLet rec (map normalizeBind binds) (normalizeJoins rest)
 AstCase scrut b typ alts->AstCase (normalizeJoins scrut) b typ (map normalizeAlt alts)
 AstApp fun args->AstApp fun args
 AstCon con args reps->AstCon con args reps
 AstOp op args reps ticks->AstOp op args reps ticks
 AstLit lit->AstLit lit
 AstTick tick body->AstTick tick (normalizeJoins body)
 where
 normalizeBind (AstBind b rhs)=AstBind b (normalizeRhs rhs)
 normalizeRhs (AstClosure update ccs captures args body reps dead)=
   AstClosure update ccs captures args (normalizeJoins body) reps dead
 normalizeRhs (AstConRhs tag con args ticks)=AstConRhs tag con args ticks
 normalizeAlt (AstAlt con fields branch)=AstAlt con fields (normalizeJoins branch)
lookupLocal :: Scope -> AstIdent -> Either String LexicalCapture
lookupLocal scope ident=case [c | c<-scope,captureIdentity c==ident] of
 [c]->Right c
 _->Left "lexical local/capture is missing or ambiguous in source scope"
count :: [AstRep] -> Scope -> Int
count reps=length . filter ((==reps) . captureReps)
lifted,word :: [AstRep]
lifted=[AstRep "lifted"]
word=[AstRep "int"]
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just ordinal))=
 not (null n) && ordinal>=0 && ordinal<=2147483647
validLocal _=False
key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" n p ordinal)
 | not (null u),not (null m),not (null n),maybe True (\o->o>=0 && o<=2147483647) ordinal=
 Just (LM.Identity "binding" u m n "v" (fmap fromInteger ordinal) p)
key _=Nothing
canonical :: Entity -> String -> AstIdent -> Bool
canonical entity name ident=identEntity ident==entity && identUnit ident==Just "ghc-internal"
 && identModule ident==Just "GHC.Internal.Types" && identName ident==name
 && identNamespace ident==(if entity==TyconEntity then "t" else "d")
 && identParent ident==Nothing && identOrdinal ident==Nothing

-- Free source locals include deferred closure capture lists, not the code
-- of those closures as if it ran in the allocating method.
-- See Note [B3 Native Plan Stm Perf]: bound idents travel in a 'Set'
-- and results accumulate through a difference list, so the pass is a
-- single O(N log N) traversal; order and duplicates match 'nub'.
free :: AstExpr -> [AstIdent]
free expression = ordNubOn show (freeGo Set.empty expression [])
 where
  freeGo bound expr rest = case expr of
    AstApp f args -> pushBound bound (f : vars args) rest
    AstOp _ args _ _ -> pushBound bound (vars args) rest
    AstCon _ args _ -> pushBound bound (vars args) rest
    AstCase scrut b _ alts -> freeGo bound scrut
      (foldr (\(AstAlt _ fields body) acc -> freeGo (extendBound bound b fields) body acc) rest alts)
    AstLet _ binds restExpr ->
      let bound' = extendBinds bound binds
      in foldr (\(AstBind _ r) acc -> rhsFreeGo bound' r acc) (freeGo bound' restExpr rest) binds
    AstLetNoEscape _ binds restExpr ->
      let bound' = extendBinds bound binds
      in foldr (\(AstBind _ r) acc -> rhsFreeGo bound' r acc) (freeGo bound' restExpr rest) binds
    _ -> rest
  vars args=[v | AstVar v<-args]
  rhsFreeGo bound AstClosure{closureFree=captures} rest = pushBound bound captures rest
  rhsFreeGo bound (AstConRhs _ _ args _) rest = pushBound bound (vars args) rest
  pushBound bound vs rest = foldr (\v acc -> if Set.member (show v) bound then acc else v : acc) rest vs
  extendBound bound b fields = foldr (Set.insert . show . binderIdent) bound (b : fields)
  extendBinds bound binds = foldr (Set.insert . show . binderIdent . (\(AstBind b _) -> b)) bound binds

-- Unlike the older thunk-only walk, this free-variable pass models each
-- letrec binder in its RHS scope and keeps nonrecursive RHSs outside their
-- binder scope. It also removes case binders only from their alternatives.
scopedLocalFree :: AstExpr -> [AstIdent]
scopedLocalFree expression = ordNubOn show (scopedGo Set.empty expression [])
 where
  -- See Note [B3 Native Plan Stm Perf]: bound idents travel in a 'Set'
  -- and results accumulate through a difference list, so the pass is a
  -- single O(N log N) traversal; order and duplicates match 'nub'.
  scopedGo bound expr rest = case expr of
    AstApp fun args -> pushBound bound (fun : [v | AstVar v <- args]) rest
    AstCon _ args _ -> pushBound bound [v | AstVar v <- args] rest
    AstOp _ args _ _ -> pushBound bound [v | AstVar v <- args] rest
    AstCase scrut binder _ alts -> scopedGo bound scrut
      (foldr (\(AstAlt _ fields body) acc ->
        scopedGo (extendBound bound binder fields) body acc) rest alts)
    AstLet recursive binds restExpr ->
      let boundIds = [binderIdent b | AstBind b _ <- binds]
          bound' = foldr (Set.insert . show) bound boundIds
          rhsItems = concatMap scopedRhsFree binds
          prefix = if recursive
            then filter (\v -> not (Set.member (show v) (Set.fromList (map show boundIds)))) rhsItems
            else rhsItems
      in prefix ++ scopedGo bound' restExpr rest
    AstLetNoEscape recursive binds restExpr ->
      let boundIds = [binderIdent b | AstBind b _ <- binds]
          bound' = foldr (Set.insert . show) bound boundIds
          rhsItems = concatMap scopedRhsFree binds
          prefix = if recursive
            then filter (\v -> not (Set.member (show v) (Set.fromList (map show boundIds)))) rhsItems
            else rhsItems
      in prefix ++ scopedGo bound' restExpr rest
    AstTick _ body -> scopedGo bound body rest
    _ -> rest
  pushBound bound vs rest = foldr (\v acc -> if Set.member (show v) bound then acc else v : acc) rest vs
  extendBound bound binder fields =
    foldr (Set.insert . show . binderIdent) bound (binder : fields)
  scopedRhsFree (AstBind _ AstClosure{closureFree=captures})=captures
  scopedRhsFree (AstBind _ (AstConRhs _ _ args _))=[v | AstVar v<-args]
