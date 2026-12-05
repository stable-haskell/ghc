-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Compiler-owned lexical entries. Logical thunk arity is zero; its Info
-- factory's execution extent is the captured word/reference bank geometry.
module ModuleLexicalInfo
 ( LexicalInfo (..), LiteralUse (..), lexicalInfoLabel, lexicalInfoOwner
 , lexicalInfoPath, lexicalInfoFunction, lexicalMethodInfo, deriveLexicalInfos
 , deriveMemberLexicalInfos
 , deriveLiteralUses
 , lexicalLiteralPool, lexicalGlobalRefs
 , encodeLexicalInfo, decodeLexicalInfo, encodeLiteralUse, decodeLiteralUse
 , validateLexicalInfoRows, validateLexicalInfoRowsWithLocals, validateLiteralUses
 , encodeLocal, decodeLocal, encodeCapture, decodeCaptures ) where
import Control.Monad (unless)
import Data.List (sort,sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (JVal (..))
import FinishedMethod (MethodInfo (..),InfoKind (Thunk,ReturnPoint))
import ModuleApplyTailLower (staticWordLiteral)
import ModuleLexicalThunkPlan
import PlanModel (PJson (..),asObj,asArr,asStr,asInt,planField)

data LexicalInfo
 = LexicalThunkInfo LM.Identity Integer AstIdent [Int] [LexicalCapture] (Maybe AstIdent)
 | LexicalResumeInfo LM.Identity Integer Integer [Int] [LexicalCapture] (Maybe AstIdent)
 deriving (Eq,Show)
data LiteralUse=LiteralUse
 { luEntryLabel :: Integer,luIndex :: Int,luPath :: [Int],luBytes :: String }
 deriving (Eq,Show)
lexicalInfoLabel :: LexicalInfo -> Integer
lexicalInfoLabel (LexicalThunkInfo _ label _ _ _ _)=label
lexicalInfoLabel (LexicalResumeInfo _ label _ _ _ _)=label
lexicalInfoOwner :: LexicalInfo -> LM.Identity
lexicalInfoOwner (LexicalThunkInfo owner _ _ _ _ _)=owner
lexicalInfoOwner (LexicalResumeInfo owner _ _ _ _ _)=owner
lexicalInfoPath :: LexicalInfo -> [Int]
lexicalInfoPath (LexicalThunkInfo _ _ _ path _ _)=path
lexicalInfoPath (LexicalResumeInfo _ _ _ path _ _)=path
-- | The local-function body a row is allocated under. Absent rows keep
-- the historical public-body numeric path; present rows anchor the same
-- numeric path relative to the named same-owner function body.
lexicalInfoFunction :: LexicalInfo -> Maybe AstIdent
lexicalInfoFunction (LexicalThunkInfo _ _ _ _ _ anchor)=anchor
lexicalInfoFunction (LexicalResumeInfo _ _ _ _ _ anchor)=anchor
lexicalMethodInfo :: LexicalInfo -> MethodInfo
lexicalMethodInfo row=case row of
 LexicalThunkInfo _ label _ _ captures _->let (w,r,_)=censusBanks captures in
   MethodInfo (fromInteger label) Thunk (name label) (w+r) w r w r (w/=0)
 LexicalResumeInfo _ label _ _ saved _->let (w,r,_)=censusBanks saved in
   MethodInfo (fromInteger label) ReturnPoint (name label) 1 0 1 w r False
 where name label="b"++show label

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). Order-preserving 'ordNubOn' and
-- 'allUniqueOn' over a strict 'Set' index (keyed on 'show' spellings:
-- 'AstIdent' is 'Eq'-only) replace the quadratic 'nub' scans;
-- 'walkMember' threads an exact singleton-match scope 'Map' instead
-- of repeated linear scope scans; per-call 'anchor'/'label' 'Set' and
-- 'Map' indexes replace repeated table scans; counting walks are
-- fused into one 'censusBanks' pass; and resume-entry selection is a
-- single longest-path fold instead of sort-plus-reverse. Emission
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
-- | One-pass INT/lifted/other census over captures.
censusBanks :: [LexicalCapture] -> (Int, Int, Int)
censusBanks = foldr countRep (0, 0, 0)
  where
    countRep c (ni, nr, no)
      | captureReps c == [AstRep "int"] = (ni + 1, nr, no)
      | captureReps c == [AstRep "lifted"] = (ni, nr + 1, no)
      | otherwise = (ni, nr, no + 1)
-- | Exact singleton-match scope index: 'Map' rows hold one capture
-- each, so missing and ambiguous rows refuse exactly as before.
type ScopeIx=Map.Map String [LexicalCapture]
scopeIxFrom :: [LexicalCapture] -> ScopeIx
scopeIxFrom scope = Map.fromListWith (++) [(show (captureIdentity c), [c]) | c <- scope]
scopeIxExtend :: [LexicalCapture] -> ScopeIx -> ScopeIx
scopeIxExtend caps ix = foldr (\c m -> Map.insertWith (++) (show (captureIdentity c)) [c] m) ix caps
lookupLocalIx :: ScopeIx -> AstIdent -> Either String LexicalCapture
lookupLocalIx ix ident = case Map.lookup (show ident) ix of
  Just [c] -> Right c
  _ -> Left "lexical local/capture is missing or ambiguous in source scope"

-- Source preorder is lexical path order; a thunk's allocating let precedes
-- its RHS's case nodes, and both precede the let tail. No naming heuristics.
-- Rows anchored to a local function keep the same numeric path relative
-- to that function body; the composite (anchor, path) key stays unique.
deriveLexicalInfos :: AstDoc -> LM.Identity -> Integer -> Either String [LexicalInfo]
deriveLexicalInfos doc owner base=do
 plan<-analyzeLexicalThunkPlan doc owner
 let events=sortOn eventPath (map Left (lexicalThunks plan)++map Right (lexicalCases plan))
 unless (base>=0 && base+toInteger (length events)<=2147483647) (Left "lexical placement exceeds Info index bounds")
 let indexed=zip [base+1..] events
     -- See Note [B3 Native Plan Stm Perf]: one singleton-match index
     -- replaces the per-resume linear scan; duplicates still refuse.
     entryIx=Map.fromListWith (++) [(show (thunkLocal thunk),[label]) | (label,Left thunk)<-indexed]
     entry Nothing=Right base
     entry (Just local)=case Map.lookup (show local) entryIx of
       Just [label]->Right label
       _->Left "lexical resume owner is missing or ambiguous"
 rows<-mapM (\(label,event)->case event of
   Left thunk->pure (LexicalThunkInfo owner label (thunkLocal thunk) (thunkPath thunk) (thunkCaptures thunk) Nothing)
   Right site->do labelOwner<-entry (caseEntry site)
                  pure (LexicalResumeInfo owner label labelOwner (casePath site) (caseSaved site) Nothing)) indexed
 let firstLocal=base+toInteger (length rows)
     allowed=case docLocalFunctionGroups doc owner of
       Right groups->zip (concatMap (map localFunctionIdentity . localFunctionGroupMembers) groups) [firstLocal..]
       Left _->[]
 validateLexicalInfoRows owner base allowed rows
 pure rows
 where eventPath (Left thunk)=thunkPath thunk
       eventPath (Right site)=casePath site

-- | Source-derived lexical rows for static local-function bodies. Each
-- member body is walked with its materialized physical environment plus
-- its formals in scope, known group members as saturated-only callees,
-- and thunk captures expanded through the accepted closure analysis
-- (functions never become values). Rows anchor to the member identity,
-- carry member-relative numeric paths, and take globally dense labels
-- from @first@ in anchor order. The @anchors@ argument must cover every
-- planned local function in exact source order and labels, including
-- event-free members that emit no rows; anchors are never invented from
-- whichever functions happen to emit resume events. Only two-way data
-- suspensions, single boxed-Int suspensions, ordinary updatable thunks
-- and current constructors are admitted; anything else refuses loudly.
deriveMemberLexicalInfos :: AstDoc -> LM.Identity -> Integer -> [(AstIdent, Integer)]
 -> Either String [LexicalInfo]
deriveMemberLexicalInfos doc owner first anchors = do
  unless (allUniqueOn show (map fst anchors))
    (Left "member lexical anchors repeat a source identity")
  body <- case
    [body | AstBindGroup _ bindings<-astItems doc
          ,AstBind binder AstClosure{closureBody=body}<-bindings
          ,sameOwner (binderIdent binder) owner] of
     [one]->Right one
     _->Left "member lexical Info owner body is missing or ambiguous"
  (groups, _) <- deriveLocalClosureEnvironments body
  let fns = (localFunctionGroupMembers =<< groups)
        ++ map snd (docClosedValueFunctions body)
  specs <- mapM (\fn -> pure (localFunctionIdentity fn
    , localFunctionPhysicalCaptureReps fn, localFunctionArgs fn, localFunctionBody fn)) fns
  let specIds = map (\(i,_,_,_) -> i) specs
      anchorIx = Set.fromList (map (show . fst) anchors)
  unless (allUniqueOn show specIds)
    (Left "member lexical rows repeat a source identity")
  unless (all (`Set.member` anchorIx) (map show specIds))
    (Left "member lexical row names a function outside the planned anchors")
  events <- concat <$> mapM (memberEvents doc fns) specs
  let ordered = sortOn (\(ident, event) -> (anchorKey (Just ident), memberEventPath event)) events
      labels = [first..]
      indexed = zip labels ordered
      -- See Note [B3 Native Plan Stm Perf]: first-wins and
      -- singleton-match indexes replace the per-resume linear scans.
      anchorMap = Map.fromList [(show ident, fl) | (ident, fl) <- anchors]
      entryIx = Map.fromListWith (++) [((show m, show (thunkLocal thunk)), [n]) | (n, (m, Left thunk)) <- indexed]
  rows <- mapM (memberRow anchorMap entryIx) indexed
  unless (null rows) (validateLexicalInfoRows owner (first-1) anchors rows)
  pure rows
 where
  sameOwner ident ownerKey=identEntity ident==BindingEntity && identNamespace ident==LM.identNs ownerKey
   && identUnit ident==Just (LM.identUnit ownerKey) && identModule ident==Just (LM.identModule ownerKey)
   && identName ident==LM.identName ownerKey && fmap fromInteger (identOrdinal ident)==LM.identOrd ownerKey
   && identParent ident==LM.identParent ownerKey
  memberEventPath (Left thunk)=thunkPath thunk
  memberEventPath (Right site)=casePath site
  memberRow anchorMap entryIx (label, (member, event)) = case event of
    Left thunk->pure (LexicalThunkInfo owner label (thunkLocal thunk)
      (thunkPath thunk) (thunkCaptures thunk) (Just member))
    Right site->do
      entry <- case caseEntry site of
        Just local | local==member -> case Map.lookup (show local) anchorMap of
          Just fl->Right fl
          _->Left "member resume owner lacks a local-function label"
        Just local -> case Map.lookup (show member, show local) entryIx of
          Just [n]->Right n
          _->Left "member resume entry is missing or ambiguous"
        Nothing->Left "member resume lacks a source entry"
      pure (LexicalResumeInfo owner label entry (casePath site) (caseSaved site) (Just member))

memberEvents :: AstDoc -> [LocalFunction] -> (AstIdent, [LexicalCapture], [AstBinder], AstExpr)
 -> Either String [(AstIdent, Either LexicalThunk LexicalCase)]
memberEvents doc fns (member, physical, args, body) = do
  let seed = physical ++ [LexicalCapture (binderIdent a) (binderReps a) | a<-args]
      static = [(localFunctionIdentity fn, length (localFunctionArgs fn)) | fn<-fns]
  (thunks, cases) <- walkMember doc fns (Just member) [] seed (scopeIxFrom seed) static lifted body
  pure ([(member, Left thunk) | thunk<-thunks] ++ [(member, Right site) | site<-cases])

-- | Row walk over one member body. Mirrors the entry-body lexical walk
-- case for case, except thunk captures expand through the accepted
-- closure analysis, multi-way data suspensions record per-alternative
-- branches, string literals refuse (no member literal pool exists),
-- and bare constructor tails validate without recording facts.
walkMember :: AstDoc -> [LocalFunction] -> Maybe AstIdent -> [Int] -> [LexicalCapture]
 -> ScopeIx -> [(AstIdent, Int)] -> [AstRep] -> AstExpr -> Either String ([LexicalThunk], [LexicalCase])
walkMember doc fns entry path scope scopeIx static expected expr = case expr of
  AstLet False [AstBind b r] rest -> do
    unless (validLocal (binderIdent b) && binderReps b==lifted
      && binderExported b==Nothing && Map.notMember (show (binderIdent b)) scopeIx)
      (Left "member let binder is not one fresh lifted local")
    nested <- case r of
      AstClosure "updatable" "current" captures [] cbody (Just reps) dead
        | reps==lifted && dead/=Just True -> do
          unless (allUniqueOn show captures) (Left "member local thunk repeats a capture")
          let visible = [(captureIdentity c, captureReps c) | c<-scope]
          (_, physical) <- lowerKnownCaptureList fns visible captures
          captured <- mapM (lookupLocalIx scopeIx) physical
          -- See Note [B3 Native Plan Stm Perf]: one census pass
          -- replaces the three counting walks over 'captured'.
          let (capturedInts, capturedLifted, capturedOthers) = censusBanks captured
          unless (capturedOthers==0 && capturedInts<=64 && capturedLifted<=64)
            (Left "member local thunk capture layout is outside INT/REF banks")
          (thunks, cases) <- walkMember doc fns (Just (binderIdent b)) (path++[0]) captured
            (scopeIxFrom captured) static lifted cbody
          pure (LexicalThunk (binderIdent b) path captured cbody : thunks, cases)
      AstConRhs "current" con args ticks | ticks==Nothing || ticks==Just [] -> do
        memberConstructor doc scope con args
        pure ([], [])
      _ -> Left "member let is not an ordinary updatable thunk or current constructor"
    (tailThunks, tailCases) <- walkMember doc fns entry (path++[1]) (scope++[capture b])
      (scopeIxExtend [capture b] scopeIx) static expected rest
    pure (fst nested ++ tailThunks, snd nested ++ tailCases)
  AstLet True _ rest -> do
    (tailThunks, tailCases) <- walkMember doc fns entry (path++[1]) scope scopeIx static expected rest
    pure (tailThunks, tailCases)
  AstCase scrut b (AlgAlt _) alts | length alts==2 -> do
    unless (validLocal (binderIdent b) && Map.notMember (show (binderIdent b)) scopeIx
      && binderReps b==lifted && all validMemberAlt alts
      && allUniqueOn show (map altCon alts))
      (Left "member two-way case binders/constructors are not fresh distinct data")
    unless (case scrut of AstApp{}->True; _->False)
      (Left "member two-way case scrutinee is not a suspended application")
    scrutFacts <- walkMember doc fns entry (path++[0]) scope scopeIx static lifted scrut
    branched <- mapM (\(n, AstAlt _ fields branch) ->
      walkMember doc fns entry (path++[1,n]) (scope++map capture (b:fields))
        (scopeIxExtend (map capture (b:fields)) scopeIx) static expected branch) (zip [0..] alts)
    -- Continuation liveness spans the syntactic alternative frees plus the
    -- transitive physical environments of known callees invoked in either
    -- branch: knownTailCall stages callee physicals from resume locals, so
    -- a callee env (e.g. a self/recursive caller's own data capture) that
    -- is not spelled in the branch must still survive the suspension.
    -- See Note [B3 Native Plan Stm Perf]: one 'Set' plus one census
    -- pass replace the nubbed membership scan and triple walks.
    let synFree = concatMap (altFree b) alts
        keepIx = Set.fromList (map show (synFree ++ calleeEnvFree synFree))
        saved = [c | c<-scope, Set.member (show (captureIdentity c)) keepIx]
        (savedInts, savedLifted, savedOthers) = censusBanks saved
    unless (savedOthers==0 && savedInts<=64 && savedLifted<=64)
      (Left "member continuation needs unsupported saved representation")
    pure (fst scrutFacts ++ concatMap fst branched,
      LexicalCase entry path lifted saved : snd scrutFacts ++ concatMap snd branched)
  AstCase scrut b (PrimAlt rep) [AstAlt DefaultAlt [] body] -> do
    unless (validLocal (binderIdent b) && Map.notMember (show (binderIdent b)) scopeIx
      && [rep]==word) (Left "member primop case is not a fresh INT binder")
    scrutFacts <- walkMember doc fns entry (path++[0]) scope scopeIx static [rep] scrut
    (branchThunks, branchCases) <- walkMember doc fns entry (path++[1])
      (scope++[capture b]) (scopeIxExtend [capture b] scopeIx) static expected body
    pure (fst scrutFacts ++ branchThunks, snd scrutFacts ++ branchCases)
  AstCase scrut b typ [AstAlt con fields branch] -> do
    unless (validLocal (binderIdent b) && Map.notMember (show (binderIdent b)) scopeIx
      && all validLocal (map binderIdent fields)
      && allUniqueOn show (binderIdent b:map binderIdent fields)
      && all ((`Map.notMember` scopeIx) . show . binderIdent) fields)
      (Left "member case binder/fields are not fresh source locals")
    (incoming, suspends) <- case (typ, con, fields, scrut) of
      (AlgAlt tc, DataAlt dc, [field], AstApp{}) | canonical TyconEntity "Int" tc
        && canonical ConstructorEntity "I#" dc && binderReps field==word ->
          Right (lifted, True)
      _ -> Left "member single case is outside single boxed-Int alternatives"
    unless (binderReps b==incoming) (Left "member case binder representation disagrees")
    scrutFacts <- walkMember doc fns entry (path++[0]) scope scopeIx static incoming scrut
    -- Same known-callee physical-environment closure as the two-way case:
    -- the single continuation may transfer into a known function whose
    -- data environment is read from resume locals, not spelled locally.
    -- See Note [B3 Native Plan Stm Perf]: one 'Set' plus one census
    -- pass replace the nubbed membership scan and triple walks.
    let synFree = free branch
        keepIx = Set.fromList (map show (synFree ++ calleeEnvFree synFree))
        saved = [c | c<-scope, Set.member (show (captureIdentity c)) keepIx]
        (savedInts, savedLifted, savedOthers) = censusBanks saved
    unless (savedOthers==0 && savedInts<=64 && savedLifted<=64)
      (Left "member continuation needs unsupported saved representation")
    (branchThunks, branchCases) <- walkMember doc fns entry (path++[1])
      (scope++map capture (b:fields)) (scopeIxExtend (map capture (b:fields)) scopeIx) static expected branch
    pure (fst scrutFacts ++ branchThunks,
      (if suspends then (LexicalCase entry path incoming saved :) else id) (snd scrutFacts ++ branchCases))
  AstApp fun args -> case lookup fun static of
    Just arity -> do
      unless (length args==arity) (Left "known member function use is not saturated")
      actuals <- mapM (memberArgReps doc scope) args
      unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
        (Left "member call has an unsupported actual representation")
      pure ([], [])
    Nothing -> do
      funRep <- memberValueReps doc scope fun
      unless (funRep==lifted && expected==lifted) (Left "member value call is not a lifted result")
      actuals <- mapM (memberArgReps doc scope) args
      unless (length args<=64 && all (`elem` [word,lifted,[AstRep "addr"],[]]) actuals)
        (Left "member call has an unsupported actual representation")
      pure ([], [])
  AstOp (PrimOp op) args reps Nothing -> do
    let arity = if op=="notI#" then 1 else 2
    unless (op `elem` ["andI#","orI#","xorI#","notI#"] && length args==arity
      && reps==word && expected==word) (Left "member primitive is not an exact INT bit operation")
    actuals <- mapM (memberArgReps doc scope) args
    unless (all (==word) actuals) (Left "member INT bit operation has a non-INT operand")
    pure ([], [])
  AstCon _ args _ -> do
    actuals <- mapM (memberArgReps doc scope) args
    unless (all (`elem` [word,lifted]) actuals) (Left "member constructor tail disagrees with source operand representations")
    pure ([], [])
  AstTick _ body -> walkMember doc fns entry path scope scopeIx static expected body
  _ -> Left "member body has unsupported control/value flow"
 where
  validMemberAlt (AstAlt (DataAlt _) fields _) =
    all validLocal (map binderIdent fields) && all ((==lifted) . binderReps) fields
  validMemberAlt _ = False
  altCon (AstAlt con _ _) = con
  -- See Note [B3 Native Plan Stm Perf]: one binder 'Set' per
  -- alternative replaces the per-free-variable linear scan.
  altFree binder (AstAlt _ fields branch) =
    let boundIx = Set.fromList (map (show . binderIdent) (binder:fields))
    in filter ((`Set.notMember` boundIx) . show) (free branch)
  -- Transitive data environment of known callees invoked under a
  -- continuation: each callee's materialized physical captures are
  -- already transitively closed (self/mutual code identities never enter
  -- the REF bank), so their union is the exact implicit liveness the
  -- syntactic free list omits. Scoped to data locals; code identities
  -- never match a scope capture.
  calleeEnvFree frees =
    ordNubOn show [p | fid <- frees, fn <- fns
           , localFunctionIdentity fn == fid
           , p <- localFunctionPhysicalCaptures fn]

memberArgReps :: AstDoc -> [LexicalCapture] -> AstArg -> Either String [AstRep]
memberArgReps doc scope (AstVar v) = memberValueReps doc scope v
memberArgReps _ _ (AstLitArg literal@(NumberLiteral "int" _)) = do
  _ <- staticWordLiteral literal
  pure word
memberArgReps _ _ _ = Left "member literal actual is outside source INT"

memberValueReps :: AstDoc -> [LexicalCapture] -> AstIdent -> Either String [AstRep]
memberValueReps doc scope ident
  | validLocal ident = captureReps <$> lookupLocal scope ident
  | otherwise = do
      full <- maybe (Left "member global value lacks a full identity") Right (key ident)
      let externals = [(reps, dead) | AstExternal i _ _ _ reps dead<-astExternals doc, i==ident]
      if LM.identUnit full==astUnit doc && LM.identModule full==astModule doc
        then case ([binderReps b | AstBindGroup _ bs<-astItems doc, AstBind b _<-bs, binderIdent b==ident]
              ++[binderReps b | AstString b _<-astItems doc, binderIdent b==ident], externals) of
          ([r], []) -> Right r
          _ -> Left "member owned value is missing or has conflicting declarations"
        else case externals of
          ([(Just r, dead)]) | dead/=Just True -> Right r
          _ -> Left "member external value lacks a unique typed nondead declaration"

memberConstructor :: AstDoc -> [LexicalCapture] -> AstIdent -> [AstArg] -> Either String ()
memberConstructor doc scope ident args = do
  reps <- memberConstructorLayout doc ident
  actuals <- mapM (memberArgReps doc scope) args
  unless (actuals==map (:[]) reps) (Left "member constructor fields disagree with source operand representations")

memberConstructorLayout :: AstDoc -> AstIdent -> Either String [AstRep]
memberConstructorLayout doc ident = do
  (tc, tag) <- case [(tc, tag) | AstConstructor i tc tag arity (FieldReps layout)<-astConstructors doc
                      , i==ident, arity==toInteger (length layout)] of
    [(tc, tag)] | tag>0 && tag<=2147483647 -> Right (tc, tag)
    _ -> Left "member constructor lacks one exact source field layout"
  unless ([tags | AstTycon t tags<-astTycons doc, t==tc] /= []
    && case [tags | AstTycon t tags<-astTycons doc, t==tc] of
      [tags] -> length [() | (c,n)<-tags, c==ident, n==tag]==1
      _ -> False) (Left "member constructor parent/tag is ambiguous")
  reps <- case [layout | AstConstructor i _ _ arity (FieldReps layout)<-astConstructors doc
                      , i==ident, arity==toInteger (length layout)] of
    [layout] -> Right layout
    _ -> Left "member constructor lacks one exact source field layout"
  -- See Note [B3 Native Plan Stm Perf]: one census pass over 'reps'
  -- replaces the two filter-count walks plus the spelling walk.
  let (repInts, repLifted, repOthers) = foldr countRep (0 :: Int, 0 :: Int, 0 :: Int) reps
      countRep r (i, l, o) = case repSpelling r of
        "int" -> (i + 1, l, o)
        "lifted" -> (i, l + 1, o)
        _ -> (i, l, o + 1)
  unless (repInts<=64 && repLifted<=64 && repOthers==0)
    (Left "member constructor has unsupported field representation")
  pure reps

-- | Anchor identities render as binding/v/name/ord/parent on both the
-- Haskell and Java sides of the wire contract.
anchorKey :: Maybe AstIdent -> String
anchorKey Nothing=""
anchorKey (Just ident)="binding/v/"++identName ident
 ++"/"++maybe "-1" show (identOrdinal ident)++"/"++maybe "" id (identParent ident)

validateLexicalInfoRows :: LM.Identity -> Integer -> [(AstIdent,Integer)] -> [LexicalInfo] -> Either String ()
validateLexicalInfoRows owner base anchors rows=
 validateLexicalInfoRowsWithLocals owner base [] anchors rows

-- | Lexical rows over the approved anchor placement: the label vector is
-- the dense physical block @[base+1..]@ skipping exactly the validated
-- same-owner local-function labels. Only those reserved labels may be
-- absent; arbitrary holes and public entries still refuse. Source order
-- stays the composite @(anchor, path)@ preorder.
validateLexicalInfoRowsWithLocals :: LM.Identity -> Integer -> [Integer] -> [(AstIdent,Integer)] -> [LexicalInfo] -> Either String ()
validateLexicalInfoRowsWithLocals owner base localLabels anchors rows=do
 -- See Note [B3 Native Plan Stm Perf]: one label 'Set' plus
 -- first-occurrence dedup checks replace the repeated linear scans.
 let localIx=Set.fromList localLabels
 unless (validOwner owner && validLabel base && not (null rows) && length rows<=512 && length localLabels<=256
   && sort localLabels==localLabels && allUniqueOn id localLabels
   && all (\l -> l>base && l<=base+toInteger (length rows+length localLabels)) localLabels
   && map lexicalInfoOwner rows==replicate (length rows) owner
   && map lexicalInfoLabel rows==[x | x<-[base+1..base+toInteger (length rows+length localLabels)], Set.notMember x localIx]
   && orderedKeys==sortOn id orderedKeys
   && allUniqueOn id orderedKeys
   && allUniqueOn show [(lexicalInfoFunction row,local) | row@(LexicalThunkInfo _ _ local _ _ _)<-rows])
   (Left "lexical Info rows are not the complete dense source preorder")
 mapM_ one rows
 where
 orderedKeys=[(anchorKey (lexicalInfoFunction row),lexicalInfoPath row) | row<-rows]
 anchorIx=Set.fromList (map (show . fst) anchors)
 one row=do
   let anchor=lexicalInfoFunction row
   unless (maybe True validLocal anchor)
     (Left "lexical Info function anchor is not a local value-binding identity")
   unless (maybe True ((`Set.member` anchorIx) . show) anchor)
     (Left "lexical Info function anchor is outside the owner's local functions")
   unless (validLabel (lexicalInfoLabel row) && all (`elem` [0,1]) (lexicalInfoPath row))
     (Left "lexical Info path/label is invalid")
   case row of
     LexicalThunkInfo _ _ local _ captures _->unless (validLocal local && validCaptures captures)
       (Left "lexical thunk capture layout is invalid")
     LexicalResumeInfo _ label entry path saved anchor_->do
       unless (validCaptures saved && entry<label) (Left "lexical resume capture/entry layout is invalid")
       -- See Note [B3 Native Plan Stm Perf]: one longest-path fold
       -- replaces the per-resume sort-plus-reverse; iterating the
       -- reversed candidates keeps the longest, with ties resolving to
       -- the last row exactly as the sorted reversal did.
       let longest=foldr longer Nothing
             [(p,n) | LexicalThunkInfo _ n _ p _ anchor'<-rows,anchor'==anchor_,(p++[0]) `prefixOf` path]
           longer (p,n) acc = case acc of
             Just (q,_) | length q>=length p -> acc
             _ -> Just (p,n)
           expectedEntry=case longest of
             Just (_,n)->n
             Nothing->case anchor_ of
               Nothing->base
               Just fn->case lookup fn anchors of Just fl->fl; Nothing->base
       unless (entry==expectedEntry) (Left "lexical resume does not belong to its nearest RHS entry")

-- Identical document byte payloads in one module share one static Addr.
-- This pool is private compiler data, separate from foreign-label identities.
lexicalLiteralPool :: AstDoc -> [String]
lexicalLiteralPool doc=ordNubOn id
 [literalHexBytes literal | AstBindGroup _ bs<-astItems doc,AstBind b _<-bs
 ,Just owner<-[key (binderIdent b)],Right plan<-[analyzeLexicalThunkPlan doc owner]
 ,literal<-lexicalLiterals plan]

deriveLiteralUses :: AstDoc -> LM.Identity -> Integer -> Either String [LiteralUse]
deriveLiteralUses doc owner base=do
 plan<-analyzeLexicalThunkPlan doc owner
 infos<-deriveLexicalInfos doc owner base
 let pool=lexicalLiteralPool doc
 mapM (one infos pool) (lexicalLiterals plan)
 where
 one infos pool literal=do
   entry<-case literalEntry literal of
     Nothing->Right base
     Just local->case [n | LexicalThunkInfo _ n i _ _ Nothing<-infos,i==local] of
       [n]->Right n
       _->Left "literal use lacks its owning lexical entry"
   index<-case [i | (i,bytes)<-zip [0..] pool,bytes==literalHexBytes literal] of
     [i]->Right i
     _->Left "literal use lacks a unique source byte pool slot"
   let candidates=sortOn (length . fst)
         [(path,label) | LexicalResumeInfo _ label ownerEntry path _ Nothing<-infos
         ,ownerEntry==entry,(path++[1]) `prefixOf` literalPath literal]
       physical=case reverse candidates of (_,label):_->label; []->entry
   pure (LiteralUse physical index (literalPath literal) (literalHexBytes literal))

-- A literal executes in its innermost lexical RHS and, within that entry,
-- its innermost resumed case branch. Its owner may therefore be a resume.
-- LiteralUse paths describe the public body only; anchored member-body rows
-- have a different path root and cannot supply a public literal owner.
validateLiteralUses :: Integer -> [LexicalInfo] -> [LiteralUse] -> Either String ()
validateLiteralUses base infos uses=mapM_ one uses
 where
 one use=do
   -- See Note [B3 Native Plan Stm Perf]: longest-path folds replace
   -- the per-use sort-plus-reverse selections, with identical
   -- last-row-wins tie behavior.
   let longest cands = foldr longer Nothing cands
       longer (p,n) acc = case acc of
         Just (q,_) | length q>=length p -> acc
         _ -> Just (p,n)
       thunks=longest [(p,n) | LexicalThunkInfo _ n _ p _ Nothing<-infos,(p++[0]) `prefixOf` luPath use]
       logical=case thunks of Just (_,n)->n; Nothing->base
       resumes=longest [(p,n) | LexicalResumeInfo _ n entry p _ Nothing<-infos,entry==logical,(p++[1]) `prefixOf` luPath use]
       physical=case resumes of Just (_,n)->n; Nothing->logical
   unless (luEntryLabel use==physical && luIndex use>=0 && toInteger (luIndex use)<=2147483647
     && all (`elem` [0,1]) (luPath use) && even (length (luBytes use))
     && all isHexByte (luBytes use))
     (Left "lexical literal does not belong to its physical source block")
   where isHexByte c=('0'<=c && c<='9') || ('a'<=c && c<='f')

lexicalGlobalRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
lexicalGlobalRefs doc owner=do
 _<-analyzeLexicalThunkPlan doc owner
 body<-case [body | AstBindGroup _ bs<-astItems doc,AstBind b AstClosure{closureBody=body}<-bs,key (binderIdent b)==Just owner] of
   [body]->Right body
   _->Left "lexical reference owner is ambiguous"
 pure (ordNubOn show [full | ident<-globals body,Just full<-[key ident]])
 where
 globals expression=case expression of
   AstApp fun args->fun:vars args
   AstOp _ args _ _->vars args
   AstCon _ args _->vars args
   AstLet _ bs rest->concatMap rhsGlobals bs++globals rest
   AstCase scrut _ _ alts->globals scrut++concat [globals body | AstAlt _ _ body<-alts]
   _->[]
 vars args=[ident | AstVar ident<-args]
 rhsGlobals (AstBind _ AstClosure{closureBody=body})=globals body
 rhsGlobals (AstBind _ (AstConRhs _ _ args _))=vars args

encodeLexicalInfo :: (LM.Identity -> PJson) -> LexicalInfo -> PJson
encodeLexicalInfo identity row=object (common row++case row of
 LexicalThunkInfo _ _ local _ captures _->
   [("role",PStr "thunk"),("local",encodeLocal local),("source_arity",PInt 0),("captures",PArr (map encodeCapture captures))]
 LexicalResumeInfo _ _ entry _ saved _->
   [("role",PStr "resume"),("entry_label",PInt entry),("incoming",PArr [PStr "lifted"]),("saved",PArr (map encodeCapture saved))])
 where common info=[("owner",identity (lexicalInfoOwner info)),("label",PInt (lexicalInfoLabel info))
              ,("info_index",PInt (lexicalInfoLabel info)),("path",encodePath (lexicalInfoPath info))]
              ++[("function_id",encodeLocal fn) | Just fn<-[lexicalInfoFunction info]]

decodeLexicalInfo :: (String -> JVal -> Either String LM.Identity) -> String -> JVal -> Either String LexicalInfo
decodeLexicalInfo identity ctx value=do
 fields<-asObj ctx value
 role<-fieldStr fields "role"
 let common=["owner","label","info_index","path","role"]
 keys ctx (common++case role of "thunk"->["local","source_arity","captures"]; "resume"->["entry_label","incoming","saved"]; _->[]) ["function_id"] fields
 owner<-planField "owner" fields >>= identity (ctx++".owner")
 label<-fieldInt fields "label"
 index<-fieldInt fields "info_index"
 path<-planField "path" fields >>= decodePath
 anchor<-case lookup "function_id" fields of
   Nothing->pure Nothing
   Just raw->Just <$> (decodeLocal raw)
 unless (validOwner owner && validLabel label && index==label) (Left "lexical label/index mismatch")
 case role of
   "thunk"->do
     local<-planField "local" fields >>= decodeLocal
     arity<-fieldInt fields "source_arity"
     captures<-planField "captures" fields >>= decodeCaptures
     unless (arity==0) (Left "captured source thunk must remain nullary")
     pure (LexicalThunkInfo owner label local path captures anchor)
   "resume"->do
     entry<-fieldInt fields "entry_label"
     incoming<-planField "incoming" fields >>= asArr "lexical incoming" >>= mapM (asStr "lexical incoming[]")
     saved<-planField "saved" fields >>= decodeCaptures
     unless (validLabel entry && entry<label && incoming==["lifted"]) (Left "lexical resume incoming/entry contract is invalid")
     pure (LexicalResumeInfo owner label entry path saved anchor)
   _->Left "unknown lexical Info role"

encodeLiteralUse :: LiteralUse -> PJson
encodeLiteralUse use=object [("entry_label",PInt (luEntryLabel use)),("index",PInt (toInteger (luIndex use)))
 ,("path",encodePath (luPath use)),("bytes",PStr (luBytes use))]
decodeLiteralUse :: JVal -> Either String LiteralUse
decodeLiteralUse value=do
 fields<-asObj "lexical literal use" value
 keys "lexical literal use" ["entry_label","index","path","bytes"] [] fields
 entry<-fieldInt fields "entry_label"
 index<-fieldInt fields "index"
 path<-planField "path" fields >>= decodePath
 bytes<-fieldStr fields "bytes"
 unless (validLabel entry && validLabel index && even (length bytes)
   && all isHexByte bytes) (Left "invalid lexical literal use")
 pure (LiteralUse entry (fromInteger index) path bytes)
 where isHexByte c=('0'<=c && c<='9') || ('a'<=c && c<='f')

encodeCapture :: LexicalCapture -> PJson
encodeCapture cap=object [("id",encodeLocal (captureIdentity cap)),("rep",PStr (case captureReps cap of [AstRep r]->r; _->"invalid"))]
decodeCaptures :: JVal -> Either String [LexicalCapture]
decodeCaptures value=do
 rows<-asArr "lexical captures" value >>= mapM one
 unless (validCaptures rows) (Left "lexical captures are duplicated or exceed physical banks")
 pure rows
 where one val=do fields<-asObj "lexical capture" val
                  keys "lexical capture" ["id","rep"] [] fields
                  ident<-planField "id" fields >>= decodeLocal
                  rep<-fieldStr fields "rep"
                  unless (rep `elem` ["int","lifted"]) (Left "unsupported lexical capture representation")
                  pure (LexicalCapture ident [AstRep rep])
encodeLocal :: AstIdent -> PJson
encodeLocal ident=object ([("entity",PStr "binding"),("name",PStr (identName ident)),("ns",PStr "v")]
 ++[("ord",PInt n) | Just n<-[identOrdinal ident]]++[("parent",PStr p) | Just p<-[identParent ident]])
decodeLocal :: JVal -> Either String AstIdent
decodeLocal value=do
 fields<-asObj "lexical local" value
 keys "lexical local" ["entity","name","ns","ord"] ["parent"] fields
 entity<-fieldStr fields "entity"
 name<-fieldStr fields "name"
 ns<-fieldStr fields "ns"
 ordinal<-fieldInt fields "ord"
 parent<-case lookup "parent" fields of Nothing->pure Nothing; Just val->Just <$> asStr "lexical local.parent" val
 let ident=AstIdent BindingEntity Nothing Nothing ns name parent (Just ordinal)
 unless (entity=="binding" && validLocal ident) (Left "invalid lexical local identity")
 pure ident
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name parent (Just ordinal))=
 not (null name) && maybe True (not . null) parent && validLabel ordinal
validLocal _=False
validCaptures :: [LexicalCapture] -> Bool
-- See Note [B3 Native Plan Stm Perf]: one census pass plus a 'Set'
-- uniqueness check replace the two counting walks, the spelling walk
-- and the quadratic 'nub' scan.
validCaptures captures=all (validLocal . captureIdentity) captures
 && allUniqueOn show (map captureIdentity captures)
 && let (w,r,others)=censusBanks captures in w<=64 && r<=64 && others==0
encodePath :: [Int] -> PJson
encodePath=PArr . map (PInt . toInteger)
decodePath :: JVal -> Either String [Int]
decodePath value=do
 values<-asArr "lexical path" value >>= mapM (asInt "lexical path[]")
 unless (all (`elem` [0,1]) values) (Left "lexical path is not a 0/1 traversal")
 pure (map fromInteger values)
validOwner :: LM.Identity -> Bool
validOwner owner=LM.identEntity owner=="binding" && LM.identNs owner=="v"
 && not (null (LM.identUnit owner)) && not (null (LM.identModule owner)) && not (null (LM.identName owner))
 && maybe True (validLabel . toInteger) (LM.identOrd owner)
validLabel :: Integer -> Bool
validLabel value=value>=0 && value<=2147483647
object :: [(String,PJson)] -> PJson
object=PObj . sortOn fst
keys :: String -> [String] -> [String] -> [(String,JVal)] -> Either String ()
-- See Note [B3 Native Plan Stm Perf]: one 'Set' replaces the three
-- linear name scans; 'keys' runs per decoded JSON object.
keys ctx required optional fields=unless (allUniqueOn id names && all (`Set.member` nameIx) required && all (`Set.member` nameIx) (required++optional))
 (Left (ctx++": missing, duplicate or unknown field")) where names=map fst fields; nameIx=Set.fromList names
fieldStr :: [(String,JVal)] -> String -> Either String String
fieldStr fields name=planField name fields >>= asStr name
fieldInt :: [(String,JVal)] -> String -> Either String Integer
fieldInt fields name=planField name fields >>= asInt name
prefixOf :: Eq a => [a] -> [a] -> Bool
prefixOf [] _=True
prefixOf (a:as) (b:bs)=a==b && prefixOf as bs
prefixOf _ _=False
key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" name parent ordinal)
 | not (null u),not (null m),not (null name),maybe True validLabel ordinal=
 Just (LM.Identity "binding" u m name "v" (fmap fromInteger ordinal) parent)
key _=Nothing
