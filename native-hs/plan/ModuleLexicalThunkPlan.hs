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
 , lifted, word, capture, lookupLocal, canonical, free ) where
import Control.Monad (unless)
import Data.List (nub)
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
  all (`elem` map binderIdent (localFunctionArgs fn))
      (filter validLocal (scopedLocalFree (localFunctionBody fn)))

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
 unless (nub source==source) (Left "closure repeats a source capture identity")
 mappings<-mapM one source
 let physical=stableNub (concatMap physicalCaptureIdentities mappings)
 validatePhysicalLayout visible physical
 pure (mappings,physical)
 where
  one ident=case [fn | fn<-functions,localFunctionIdentity fn==ident] of
   [fn]->do
    unless (all (\physicalIdent -> lookup physicalIdent visible `elem` [Just word,Just lifted])
        (localFunctionPhysicalCaptures fn))
      (Left "known function transitive capture is missing from its allocating lexical scope")
    pure (LocalFunctionCapture ident (localFunctionPhysicalCaptures fn))
   []->case lookup ident visible of
    Just reps | validLocal ident && reps `elem` [word,lifted]->pure (LocalFunctionCapture ident [ident])
    _->Left "closure data capture is missing from its allocating lexical scope"
   _->Left "closure known function capture is ambiguous"
  stableNub=go []
  go _ []=[]
  go seen (x:xs) | x `elem` seen=go seen xs
                 | otherwise=x:go (x:seen) xs

validatePhysicalLayout :: [(AstIdent,[AstRep])] -> [AstIdent] -> Either String ()
validatePhysicalLayout visible physical=do
 unless (nub physical==physical) (Left "closure physical environment repeats an identity")
 reps<-mapM (\ident->maybe (Left "physical closure capture is absent from its allocating scope") Right (lookup ident visible)) physical
 unless (all (`elem` [word,lifted]) reps
     && length (filter (==word) reps)<=64 && length (filter (==lifted) reps)<=64)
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
   unless (nub ids==ids && all distinctArgs declared)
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
   unless (nub (closureFree closure)==closureFree closure)
     (Left "recursive local function repeats a source capture")
   pure (LocalFunction ident (closureArgs closure) (closureFree closure) [] [] [] (closureBody closure))
  localCandidate _=Left "recursive group contains a non-function binding"

  validateFunction scope ids visible fn = do
   let args=map binderIdent (localFunctionArgs fn)
       physicalVisible=[(i,reps) | i<-localFunctionPhysicalCaptures fn,Just reps<-[lookup i visible]]
       functionVisible=[(localFunctionIdentity target,lifted) | target<-scope]
       fnVisible=functionVisible++physicalVisible++[(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
   unless (all (capturedInScope scope ids args fnVisible) (localFunctionSourceCaptures fn))
     (Left "recursive local function capture is outside lexical scope")
   let needed=filter validLocal (scopedLocalFree (localFunctionBody fn))
       available=args++localFunctionSourceCaptures fn
   unless (all (`elem` available) needed)
     (Left "recursive local function body has an uncaptured local dependency")
   checkUses scope fnVisible (localFunctionBody fn)
  convertFunction scope ids visible fn = do
   let src=localFunctionSourceCaptures fn
   mapping <- mapM (expandCapture scope ids visible []) src
   let physical=stableNub (concatMap snd mapping)
   validatePhysicalLayout visible physical
   unless (length (localFunctionArgs fn)+length [i | i<-physical,lookup i visible==Just lifted]<=64)
     (Left "recursive function incoming REF bank exceeds capacity")
   physicalReps<-mapM (\ident->case lookup ident visible of
     Just reps | reps `elem` [word,lifted]->Right (LexicalCapture ident reps)
     _->Left "recursive function physical capture has no source representation") physical
   pure fn{localFunctionCaptureMap=[LocalFunctionCapture i env | (i,env)<-mapping]
          ,localFunctionPhysicalCaptures=physical
          ,localFunctionPhysicalCaptureReps=physicalReps}

  expandCapture scope ids visible visiting ident
   | ident `elem` ids =
      if ident `elem` visiting then pure (ident,[]) else do
       fn <- uniqueFunction scope ident
       -- A function edge contributes its transitive data environment.  The
       -- visited set closes self/mutual-recursive SCCs without emitting code
       -- identities into the physical REF bank.
       let direct=localFunctionSourceCaptures fn
           fnVisible=visible++[(binderIdent a,binderReps a) | a<-localFunctionArgs fn]
       expanded <- mapM (expandCapture scope ids fnVisible (ident:visiting)) direct
       pure (ident,stableNub (concatMap snd expanded))
   | otherwise = do
      unless (validLocal ident && any ((==ident) . fst) visible)
        (Left "recursive function data capture is not a visible local binding")
      reps<-maybe (Left "recursive function data capture has no source representation") Right (lookup ident visible)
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
   mapM_ (\i -> unless (isKnown scope i || validLocal i) (Left "closure free identity is invalid")) captures
   (_,physical)<-lowerKnownCaptureList scope visible captures
   let knownCallees=filter (isKnown scope) (scopedLocalFree body)
   unless (all (`elem` captures) knownCallees)
     (Left "known local call target is absent from the closure source free list")
   let staticIds=map localFunctionIdentity scope
       needed=filter (\i->validLocal i && i `notElem` staticIds) (scopedLocalFree body)
       available=physical++map binderIdent args
   unless (all (`elem` available) needed)
     (Left "closure body has a local dependency absent from its source free list")
   let functionVisible=[(localFunctionIdentity fn,lifted) | fn<-scope]
       bodyVisible = functionVisible++[(i,reps) | i<-physical,Just reps<-[lookup i visible]]
         ++[(binderIdent a,binderReps a) | a<-args]
   checkUses scope bodyVisible body
  checkBindingUse scope visible (AstBind _ (AstConRhs _ _ args _)) = mapM_ (checkValueUse scope visible) args
  checkValueUse scope visible (AstVar ident)
   | isKnown scope ident = Left "local function escapes through an argument, constructor or operation"
   | validLocal ident && lookup ident visible==Nothing = Left "local value is unavailable at its source use"
   | otherwise = Right ()
  checkValueUse _ _ (AstLitArg _) = Right ()

  capturedInScope scope ids args visible ident = validLocal ident
   && ident `notElem` args
   && (ident `elem` map fst visible || ident `elem` ids || isKnown scope ident)
  isKnown scope ident = lookupFunction scope ident/=Nothing
  lookupFunction scope ident = case [fn | fn<-scope,localFunctionIdentity fn==ident] of
   [fn]->Just fn
   _->Nothing
  uniqueFunction scope ident = maybe (Left "known local function target is ambiguous") Right (lookupFunction scope ident)
  distinctArgs fn = let args=map binderIdent (localFunctionArgs fn) in nub args==args
  validFormal binder = validLocal (binderIdent binder) && binderReps binder==lifted
  stableNub = goNub []
  goNub _ []=[]
  goNub seen (x:xs) | x `elem` seen=goNub seen xs
                    | otherwise=x:goNub (x:seen) xs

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
       let staticIds=map localFunctionIdentity known
           needed=filter (\i->validLocal i && i `notElem` staticIds) (scopedLocalFree body)
           available=physical++map binderIdent args
       unless (all (`elem` available) needed)
         (Left "allocated closure body has a dependency absent from its source free list")
       let knownCallees=filter (\i->i `elem` staticIds) (scopedLocalFree body)
       unless (all (`elem` source) knownCallees)
         (Left "known local call target is absent from the closure source free list")
       let functionVisible=[(i,lifted) | i<-staticIds]
           bodyVisible = functionVisible++[(i,reps) | i<-physical,Just reps<-[lookup i visible]]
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
 (thunks,cases,literals)<-walk Nothing [] formals [] expected (normalizeJoins body)
 unless (not (null thunks) && length thunks<=256 && length cases<=256
     && nub (map thunkLocal thunks)==map thunkLocal thunks
     && nub (map thunkPath thunks)==map thunkPath thunks)
   (Left "lexical thunk inventory is empty, duplicated or outside bounds")
 pure (LexicalPlan owner thunks cases literals)
 where
 walk entry path scope static expected expression=case expression of
   AstLet False [AstBind b r] rest->do
     unless (validLocal (binderIdent b) && binderReps b==lifted
       && binderExported b==Nothing && binderIdent b `notElem` map captureIdentity scope)
       (Left "lexical let binder is not one fresh lifted local")
     nested<-case r of
       -- Updatable, single-entry and nullary join-point thunks share one
       -- allocation model: a join entered at most once needs no update
       -- frame, and treating it as updatable stays denotationally sound.
       -- See Note [General lexical function owners].
       AstClosure update "current" captures [] body (Just reps) dead
         | update `elem` ["updatable","single-entry","jumped-to"]
         , reps==lifted && dead/=Just True->do
           unless (nub captures==captures) (Left "local thunk repeats a capture")
           captured<-mapM (lookupLocal scope) captures
           unless (all ((`elem` [lifted,word]) . captureReps) captured
             && count word captured<=64 && count lifted captured<=64)
             (Left "local thunk capture layout is outside INT/REF banks")
           facts<-walk (Just (binderIdent b)) (path++[0]) captured static lifted body
           pure (append ([LexicalThunk (binderIdent b) path captured body],[],[]) facts)
       AstConRhs "current" con args ticks | ticks==Nothing || ticks==Just []->do
         constructor scope con args
         pure empty
       -- A closed first-class function value binds no row: its member entry
       -- method covers the body through the anchored member rows, while the
       -- surrounding chain keeps only the lifted value slot. The tail may
       -- pass the value to another call or invoke it saturated; both stay
       -- inside the Apply protocol because the physical environment is empty.
       AstClosure{} | Just fn<-closedFunctionValue (AstBind b r)->do
        let formals=map binderIdent (localFunctionArgs fn)
            needed=filter validLocal (scopedLocalFree (localFunctionBody fn))
        unless (all (`elem` formals) needed)
          (Left "closed function value body has a nonlocal dependency")
        pure empty
       _->Left "lexical let is not an ordinary updatable thunk or current constructor"
     let valueStatic=case closedFunctionValue (AstBind b r) of
           Just fn->[(localFunctionIdentity fn,length (localFunctionArgs fn))]
           Nothing->[]
     tailFacts<-walk entry (path++[1]) (scope++[LexicalCapture (binderIdent b) lifted]) (static++valueStatic) expected rest
     pure (append nested tailFacts)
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
     walk entry (path++[1]) scope static' expected rest
   -- Multi-way data dispatch over a suspended application (two or more
   -- data alternatives with an optional trailing DEFAULT): the entry
   -- evaluates the call, pushes one resume row, and the resume method
   -- dispatches on the delivered tag. Each alternative binds its own
   -- fields; continuation liveness spans every branch. See Note
   -- [General lexical function owners].
   AstCase scrut b typ alts@(_:_:_) | AlgAlt _<-typ->do
     unless (validLocal (binderIdent b) && binderIdent b `notElem` map captureIdentity scope
       && binderReps b==lifted)
       (Left "lexical multi-way case binder is not a fresh lifted local")
     datas<-multiDataAlts alts
     unless (case scrut of AstApp{}->True; _->False)
       (Left "lexical multi-way case scrutinee is not a suspended application")
     scrutFacts<-walk entry (path++[0]) scope static lifted scrut
     branched<-mapM (\(n,AstAlt _ fields branch)->do
       unless (all (validLocal . binderIdent) fields
         && nub (map binderIdent fields)==map binderIdent fields
         && all ((`notElem` map captureIdentity scope) . binderIdent) fields
         && binderIdent b `notElem` map binderIdent fields)
         (Left "lexical multi-way alternative binders are not fresh source locals")
       walk entry (path++[1,n]) (scope++map capture (b:fields)) static expected branch) (zip [0..] datas)
     let saved=[c | c<-scope,captureIdentity c `elem` nub (concatMap (free . altBranch) datas)]
     unless (count word saved<=64 && count lifted saved<=64
       && all ((`elem` [word,lifted]) . captureReps) saved)
       (Left "lexical multi-way continuation needs unsupported saved representation")
     pure (foldl append scrutFacts (([],[LexicalCase entry path lifted saved],[]):branched))
   AstCase scrut b typ [AstAlt con fields branch]->do
     unless (validLocal (binderIdent b) && binderIdent b `notElem` map captureIdentity scope
       && all (validLocal . binderIdent) fields
       && nub (binderIdent b:map binderIdent fields)==binderIdent b:map binderIdent fields
       && all ((`notElem` map captureIdentity scope) . binderIdent) fields)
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
     scrutFacts<-walk entry (path++[0]) scope static incoming scrut
     let saved=[c | c<-scope,captureIdentity c `elem` free branch]
     unless (count word saved<=64 && count lifted saved<=64
       && all ((`elem` [word,lifted]) . captureReps) saved)
       (Left "lexical continuation needs unsupported saved representation")
     branchFacts<-walk entry (path++[1]) (scope++map capture (b:fields)) static expected branch
     pure (append (if suspends then ([],[LexicalCase entry path incoming saved],[]) else empty)
       (append scrutFacts branchFacts))
   AstApp fun args->case lookup fun static of
     Just arity->do
       unless (length args==arity) (Left "known local function use is not saturated")
       actuals<-mapM (argReps scope) args
       unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
         (Left "lexical call has an unsupported actual representation")
       pure empty
     Nothing->do
       funRep<-valueReps scope fun
       unless (funRep==lifted && expected==lifted) (Left "lexical value call is not a lifted result")
       actuals<-mapM (argReps scope) args
       unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
         (Left "lexical call has an unsupported actual representation")
       pure empty
   AstOp (PrimOp op) args reps Nothing->do
     (arity,result)<-maybe (Left ("lexical primitive is outside the total machine-word family: "++op))
       Right (lexicalPrimop op)
     unless (length args==arity && reps==result && result==word && expected==word)
       (Left "lexical primitive arity/result disagrees with source")
     actuals<-mapM (argReps scope) args
     unless (all (==word) actuals) (Left "lexical primitive has a non-INT operand")
     pure empty
   AstCon con args _->do
     constructor scope con args
     unless (expected==lifted) (Left "lexical constructor tail must deliver a lifted value")
     pure empty
   AstLit (StringLiteral bytes) | expected==[AstRep "addr"]->
     pure ([],[],[LexicalLiteral entry path bytes])
   _->Left "lexical thunk body has unsupported control/value flow"

 argReps scope (AstVar v)=valueReps scope v
 argReps _ (AstLitArg literal@(NumberLiteral "int" _))=do
   _<-staticWordLiteral literal
   pure word
 argReps _ _=Left "lexical literal actual is outside source INT"
 valueReps scope ident
   | validLocal ident=captureReps <$> lookupLocal scope ident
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
 constructor scope ident args=do
   reps<-constructorLayout ident
   actuals<-mapM (argReps scope) args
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
 distinctCons xs=nub (map conOf xs)==map conOf xs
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
empty :: Facts
empty=([],[],[])
append :: Facts -> Facts -> Facts
append (a,b,c) (d,e,f)=(a++d,b++e,c++f)
capture :: AstBinder -> LexicalCapture
capture b=LexicalCapture (binderIdent b) (binderReps b)
formalOk :: AstBinder -> Bool
formalOk a=validLocal (binderIdent a) && binderReps a `elem` [lifted,word]
distinctFormals :: [AstBinder] -> Bool
distinctFormals args=nub (map binderIdent args)==map binderIdent args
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
free :: AstExpr -> [AstIdent]
free expression=nub (case expression of
 AstApp f args->f:vars args
 AstOp _ args _ _->vars args
 AstCon _ args _->vars args
 AstCase scrut b _ alts->free scrut++concat [filter (`notElem` (binderIdent b:map binderIdent fields)) (free body) | AstAlt _ fields body<-alts]
 AstLet _ binds rest->let bound=[binderIdent b | AstBind b _<-binds]
                      in concatMap (filter (`notElem` bound) . rhsFree) binds
                         ++filter (`notElem` bound) (free rest)
 AstLetNoEscape _ binds rest->let bound=[binderIdent b | AstBind b _<-binds]
                               in concatMap (filter (`notElem` bound) . rhsFree) binds
                                  ++filter (`notElem` bound) (free rest)
 _->[])
 where
 vars args=[v | AstVar v<-args]
 rhsFree (AstBind _ AstClosure{closureFree=captures})=captures
 rhsFree (AstBind _ (AstConRhs _ _ args _))=vars args

-- Unlike the older thunk-only walk, this free-variable pass models each
-- letrec binder in its RHS scope and keeps nonrecursive RHSs outside their
-- binder scope. It also removes case binders only from their alternatives.
scopedLocalFree :: AstExpr -> [AstIdent]
scopedLocalFree expression=nub (case expression of
 AstApp fun args->fun:[v | AstVar v<-args]
 AstCon _ args _->[v | AstVar v<-args]
 AstOp _ args _ _->[v | AstVar v<-args]
 AstCase scrut binder _ alts->scopedLocalFree scrut++concat
   [filter (`notElem` (binderIdent binder:map binderIdent fields)) (scopedLocalFree body)
   | AstAlt _ fields body<-alts]
 AstLet recursive binds rest->
   let bound=[binderIdent binder | AstBind binder _<-binds]
       rhs=concatMap scopedRhsFree binds
       scopedRhs=if recursive then filter (`notElem` bound) rhs else rhs
   in scopedRhs++filter (`notElem` bound) (scopedLocalFree rest)
 AstLetNoEscape recursive binds rest->
   let bound=[binderIdent binder | AstBind binder _<-binds]
       rhs=concatMap scopedRhsFree binds
       scopedRhs=if recursive then filter (`notElem` bound) rhs else rhs
   in scopedRhs++filter (`notElem` bound) (scopedLocalFree rest)
 AstTick _ body->scopedLocalFree body
 _->[])
 where
  scopedRhsFree (AstBind _ AstClosure{closureFree=captures})=captures
  scopedRhsFree (AstBind _ (AstConRhs _ _ args _))=[v | AstVar v<-args]
