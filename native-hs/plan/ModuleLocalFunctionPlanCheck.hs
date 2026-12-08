-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Source-derived recursive local-function conversion for upstream cgrun008.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, nub, sort)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleLexicalInfo
 (LexicalInfo (..), deriveLexicalInfos, deriveMemberLexicalInfos, decodeLexicalInfo, encodeLexicalInfo, lexicalInfoFunction
 , lexicalInfoLabel, lexicalInfoPath, validateLexicalInfoRows, validateLexicalInfoRowsWithLocals
 , LiteralUse (..), validateLiteralUses)
import ModuleLocalFunctionInfo
import ModuleLexicalThunkPlan
import ModuleRequest (decodeIdentity, encodeIdentity)
import PlanModel (renderJson)
import System.Environment (getArgs)

main :: IO ()
main = do
  syntheticControls
  anchorControls
  predicate009Controls
  predicateFamilyControls
  args <- getArgs
  path <- case args of
    [] -> pure "tests/e2e/fixtures/upstream-cgrun008/Main.jstg.json"
    [input] -> pure input
    _ -> fail "usage: local-function-plan-check [source.jstg.json]"
  raw <- readFile path
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  (owner, body) <- sourceMainSat doc
  ownerKey <- case ownerToIdentity owner of Just k -> pure k; Nothing -> fail "cgrun008 owner lacks a full binding identity"
  (groups, closures) <- either fail pure (deriveLocalClosureEnvironments body)
  lexicalRows <- either fail pure (deriveLexicalInfos doc ownerKey 0)
  functionRows <- either fail pure (deriveLocalFunctionInfos doc ownerKey 0 lexicalRows)
  let functions = concatMap localFunctionGroupMembers groups
      names = map (identName . localFunctionIdentity) functions
      sourceCaptures = map (map identName . localFunctionSourceCaptures) functions
      physicalCaptures = map (map identName . localFunctionPhysicalCaptures) functions
      functionIds = map localFunctionIdentity functions
  assert "source has two lexical recursive function groups" (length groups == 2)
  assert "local function declaration order is source-derived" (names == ["ds", "ds5"])
  assert "logical source arity remains one for both local functions"
    (map (length . localFunctionArgs) functions == [1,1])
  assert "source capture lists retain exact native order"
    (sourceCaptures == [["ds"],["ds3","ds5","ds4","ds"]])
  assert "physical function environments remove only proven static targets"
    (physicalCaptures == [[],["ds3","ds4"]])
  assert "recursive group paths are unique across nested case scopes"
    (nub (map localFunctionGroupPath groups) == map localFunctionGroupPath groups)
  assert "source Function Info rows retain exact IDs and physical representation counts"
    (map (identName . lfiIdentity) functionRows == ["ds","ds5"]
      && map (map (identName . captureIdentity) . lfiPhysicalCaptures) functionRows == [[],["ds3","ds4"]]
      && map lfiFormalArity functionRows == [1,1]
      && map (\row -> (lfiIncomingW row,lfiIncomingR row)) functionRows == [(0,1),(0,3)])
  let firstLocal = case reverse lexicalRows of row:_ -> lexicalInfoLabel row + 1; [] -> 1
      anchors = [(lfiIdentity row, lfiLabel row) | row<-functionRows]
      firstMember = firstLocal + toInteger (length functionRows)
  memberRows <- either fail pure (deriveMemberLexicalInfos doc ownerKey firstMember anchors)
  (fullRows, fullFunctions) <- either fail pure (deriveLexicalInfosWithMembers doc ownerKey 0)
  let memberAnchors = [anchor | Just anchor <- map lexicalInfoFunction memberRows]
      rowLabels = map lexicalInfoLabel memberRows
      memberLabel ident = case [lfiLabel row | row<-functionRows, lfiIdentity row==ident] of [n]->n; _-> -1
      memberThunkLabels ident = [lexicalInfoLabel row | row@(LexicalThunkInfo _ _ _ _ _ (Just anchor))<-memberRows, anchor==ident]
      resumeEntryOk (LexicalResumeInfo _ _ entry _ _ (Just member)) =
        entry==memberLabel member || entry `elem` memberThunkLabels member
      resumeEntryOk _ = False
  assert "member bodies derive anchored lexical rows" (not (null memberRows))
  assert "anchored rows name only planned members" (all (`elem` functionIds) memberAnchors)
  assert "member anchors cover every planned function in source order" (map fst anchors == functionIds)
  assert "local-function rows land dense after the unanchored entry range"
    (map lfiLabel functionRows == [firstLocal..firstLocal + toInteger (length functionRows) - 1])
  assert "member row labels continue the module-global dense sequence after the locals"
    (rowLabels == [firstMember..firstMember + toInteger (length memberRows) - 1])
  assert "composed rows order entry, locals, then anchored members"
    (fullRows == lexicalRows ++ memberRows && fullFunctions == functionRows)
  assert "member rows validate against the member label anchors"
    (case validateLexicalInfoRowsWithLocals ownerKey 0 (map snd anchors) anchors (lexicalRows ++ memberRows) of
      Right _ -> True; Left _ -> False)
  assert "every member resume enters through its member or a same-member thunk"
    (all resumeEntryOk [row | row@(LexicalResumeInfo _ _ _ _ _ _) <- memberRows])
  assert "member bodies resolve through binary member-relative paths"
    (all (all (`elem` [0,1]) . lexicalInfoPath) memberRows)
  let thunks = [closure | closure <- closures,
        any (`elem` functionIds) (localClosureSourceCaptures closure)]
  thunk <- case thunks of
    [one] -> pure one
    _ -> fail "expected one updatable thunk that captures a static-known function"
  assert "captured local function is replaced by its full data environment"
    (map identName (localClosureSourceCaptures thunk) == ["ds9","ds5"]
      && map (map identName . physicalCaptureIdentities) (localClosureCaptureMap thunk)
        == [["ds9"],["ds3","ds4"]]
      && map identName (localClosurePhysicalCaptures thunk) == ["ds9","ds3","ds4"])

  outerFn <- case indexFunction functions 0 of
    Just fn -> pure fn
    Nothing -> fail "cgrun008 source has no outer local function"
  innerFn <- case indexFunction functions 1 of
    Just fn -> pure fn
    Nothing -> fail "cgrun008 source has no inner local function"
  let outer = localFunctionIdentity outerFn
      inner = localFunctionIdentity innerFn
      missing = case localFunctionPhysicalCaptures innerFn of
        first:_ -> first
        [] -> inner
      escaped = mutateOwner owner (rewriteExpr (\expression -> case expression of
        AstApp fun _ | fun == outer -> AstApp fun [AstVar inner]
        _ -> expression)) doc
      missingEnv = mutateOwner owner (editBinding inner (removeClosureCapture missing)) doc
      missingKnownTarget = mutateOwner owner
        (editBinding (localClosureIdentity thunk) (removeClosureCapture inner)) doc
      partial = mutateOwner owner (rewriteExpr (\expression -> case expression of
        AstApp fun [_] | fun == inner -> AstApp fun []
        _ -> expression)) doc
  assert "function-as-argument escape is refused" (isLeft (deriveLocalClosureEnvironments =<< bodyFor owner escaped))
  assert "missing declared transitive capture is refused" (isLeft (deriveLocalClosureEnvironments =<< bodyFor owner missingEnv))
  assert "known local call target omitted from the real thunk free list is refused"
    (isLeft (deriveLocalClosureEnvironments =<< bodyFor owner missingKnownTarget))
  assert "partial local call is refused" (isLeft (deriveLocalClosureEnvironments =<< bodyFor owner partial))
  sample <- case functionRows of
    s:_ -> pure s
    [] -> fail "local-function Info rows are missing"
  let sampleOwner=lfiOwner sample
  encoded<-either fail pure (parseJson (renderJson (encodeLocalFunctionInfo encodeIdentity sample)))
  decoded<-either fail pure (decodeLocalFunctionInfo decodeIdentity "local_function_infos[]" encoded)
  assert "strict local-function wire row roundtrips with actual source identities and mappings" (decoded==sample)
  either fail pure (validateLocalFunctionInfoRows sampleOwner (lfiLabel sample) [sample])
  let capturedFunction=lfiIdentity sample
      overbooked=sample
        { lfiFormalArity=64, lfiFormalReps=replicate 64 "lifted"
        , lfiSourceCaptures=[capturedFunction]
        , lfiCaptureMap=[LocalFunctionCapture capturedFunction [capturedFunction]]
        , lfiPhysicalCaptures=[LexicalCapture capturedFunction [AstRep "lifted"]]
        , lfiIncomingR=65 }
  assert "wire rejects formal plus capture incoming-bank overflow"
    (isLeft (validateLocalFunctionInfoRows sampleOwner (lfiLabel sample) [overbooked]))
  putStrLn "ModuleLocalFunctionPlanCheck: cgrun008 recursive closure conversion and refusal controls passed"

syntheticControls :: IO ()
syntheticControls = do
  let local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
      binder ident = AstBinder ident [AstRep "lifted"] Nothing
      closure captures argument body = AstClosure "reentrant" "dont-care" captures [binder argument]
        body (Just [AstRep "lifted"]) Nothing
      first = local "first" 0
      second = local "second" 1
      dataA = local "data_a" 2
      dataB = local "data_b" 3
      argA = local "arg_a" 4
      argB = local "arg_b" 5
      fnA = AstBind (binder first) (closure [second,dataA] argA (AstApp second [AstVar argA]))
      fnB = AstBind (binder second) (closure [first,dataB] argB (AstApp first [AstVar argB]))
      source = AstLet False [AstBind (binder dataA) (AstConRhs "current" dataA [] Nothing)]
        (AstLet False [AstBind (binder dataB) (AstConRhs "current" dataB [] Nothing)]
          (AstLet True [fnA,fnB] (AstApp first [AstVar dataA])))
  (groups,_) <- either fail pure (deriveLocalClosureEnvironments source)
  group <- case groups of
    [one] -> pure one
    _ -> fail "mutual recursive function group missing"
  assert "mutual recursive SCC computes the complete ordered data environment"
    (map localFunctionPhysicalCaptures (localFunctionGroupMembers group)
      == [[dataA,dataB],[dataB,dataA]])
  (toA,_) <- either fail pure
    (lowerKnownCaptureList (localFunctionGroupMembers group)
      [(dataA,[AstRep "lifted"]),(dataB,[AstRep "lifted"])] [first])
  (toB,_) <- either fail pure
    (lowerKnownCaptureList (localFunctionGroupMembers group)
      [(dataA,[AstRep "lifted"]),(dataB,[AstRep "lifted"])] [second])
  assert "per-target call environments follow each function's ordered capture ABI"
    (map physicalCaptureIdentities toA==[[dataA,dataB]]
      && map physicalCaptureIdentities toB==[[dataB, dataA]])
  assert "closure allocation refuses an unavailable transitive capture"
    (isLeft (lowerKnownCaptureList (localFunctionGroupMembers group) [(dataA,[AstRep "lifted"])] [first]))
  let left = local "left" 6
      right = local "right" 7
      leftArg = local "left_arg" 8
      rightArg = local "right_arg" 9
      branch ident argument = AstLet True
        [AstBind (binder ident) (closure [ident] argument (AstApp ident [AstVar argument]))]
        (AstLit (NumberLiteral "int" "0"))
      branched = AstCase (AstLit (NumberLiteral "int" "0")) (AstBinder (local "case_arg" 10) [AstRep "int"] Nothing)
        (PrimAlt (AstRep "int"))
        [AstAlt (LitAlt (NumberLiteral "int" "0")) [] (branch left leftArg)
        ,AstAlt (LitAlt (NumberLiteral "int" "1")) [] (branch right rightArg)]
  branchGroups <- either fail pure (analyzeLocalFunctionGroups branched)
  assert "nested recursive groups have distinct case-alt source paths"
    (length branchGroups==2 && nub (map localFunctionGroupPath branchGroups)==map localFunctionGroupPath branchGroups)
  let missing = AstLet False [AstBind (binder dataA) (AstConRhs "current" dataA [] Nothing)]
        (AstLet True [AstBind (binder first) (closure [dataB,first] argA (AstApp first [AstVar argA]))]
          (AstApp first [AstVar dataA]))
  assert "missing captured local is refused despite an ambient unrelated local"
    (isLeft (analyzeLocalFunctionGroups missing))

anchorControls :: IO ()
anchorControls = do
  let owner = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
      fn = AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)
      other = AstIdent BindingEntity Nothing Nothing "v" "ds5" Nothing (Just 0)
      local name ord = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)
      unanchored = LexicalThunkInfo owner 1 (local "t" 1) [0] [] Nothing
      anchored = LexicalThunkInfo owner 2 (local "u" 2) [0] [] (Just fn)
  assert "absent anchor keeps the public-body numeric path" (lexicalInfoFunction unanchored == Nothing)
  assert "present anchor names the local function body" (lexicalInfoFunction anchored == Just fn)
  either fail pure (validateLiteralUses 0 [unanchored,anchored]
    [LiteralUse 1 0 [0,0] "41"])
  assert "an anchored row cannot own an identical public-body literal path"
    (isLeft (validateLiteralUses 0 [unanchored,anchored]
      [LiteralUse 2 0 [0,0] "41"]))
  either fail pure (validateLexicalInfoRows owner 0 [(fn,3)] [unanchored,anchored])
  assert "unknown anchor refuses" (isLeft (validateLexicalInfoRows owner 0 [] [unanchored,anchored]))
  assert "duplicated anchor and path refuses"
    (isLeft (validateLexicalInfoRows owner 0 [(fn,3)] [unanchored,anchored,anchored]))
  let clashing = LexicalThunkInfo owner 3 (local "w" 3) [0] [] (Just other)
  assert "distinct anchors may share the numeric path"
    (case validateLexicalInfoRows owner 0 [(fn,4),(other,5)] [unanchored,anchored,clashing] of
      Right _ -> True; Left _ -> False)
  let publicJson = renderJson (encodeLexicalInfo encodeIdentity unanchored)
      anchoredJson = renderJson (encodeLexicalInfo encodeIdentity anchored)
  assert "absent anchor omits the wire key" (not ("function_id" `isInfixOf` publicJson))
  assert "present anchor carries the wire key" ("function_id" `isInfixOf` anchoredJson)
  encoded <- either fail pure (parseJson anchoredJson)
  decoded <- either fail pure (decodeLexicalInfo decodeIdentity "lexical_infos[]" encoded)
  assert "anchored wire row roundtrips with its function identity" (decoded == anchored)
  let thunkInFn = LexicalThunkInfo owner 1 (local "t" 1) [0] [] (Just fn)
      resumeInFn = LexicalResumeInfo owner 2 1 [0,0,1] [] (Just fn)
  either fail pure (validateLexicalInfoRows owner 0 [(fn,3)] [thunkInFn,resumeInFn])
  let foreignEntry = LexicalResumeInfo owner 2 0 [0,0,1] [] (Just fn)
  assert "anchored resume with a foreign entry refuses"
    (isLeft (validateLexicalInfoRows owner 0 [(fn,3)] [thunkInFn,foreignEntry]))
  putStrLn "ModuleLocalFunctionPlanCheck: lexical function_id anchor contract passed"

-- | Source-derived narrow local-predicate family for upstream cgrun009:
-- takeWhile applied to a closed single-argument predicate whose body
-- saturates one Int constructor before calling the comparison. Every
-- fact below is read off the qualified fixture document; no source
-- text is matched and no analysis refusal string is altered.
predicate009Controls :: IO ()
predicate009Controls = do
  raw <- readFile "tests/e2e/fixtures/upstream-cgrun009/Main.jstg.json"
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  (owner, body) <- sourceMainSat009 doc
  ownerKey <- case ownerToIdentity owner of Just k -> pure k; Nothing -> fail "cgrun009 owner lacks a full binding identity"
  assert "cgrun009 owner declares no recursive static groups" (not (ownerHasStaticGroups doc ownerKey))
  (predBind, predBinder, predUpdate, predFree, predFormals, predBody, predTypeReps) <- case
    [(bind, binder, upd, caps, params, pbody, treps)
    | bind@(AstBind binder (AstClosure upd _ caps params pbody treps _)) <- collectBinds body
    , length params == 1] of
    [one] -> pure one
    _ -> fail "cgrun009 source must declare one exact single-argument predicate closure"
  let predIdent = binderIdent predBinder
  formal <- case predFormals of
    [argument] -> pure (binderIdent argument)
    _ -> fail "cgrun009 predicate must keep one exact formal"
  assert "predicate is a closed reentrant single-lifted-formal closure"
    (predFree == [] && predUpdate == "reentrant"
      && predTypeReps == Just [AstRep "lifted"]
      && case predFormals of
        [argument] -> binderReps argument == [AstRep "lifted"]
        _ -> False)
  let (satBinds, cmpTail) = unwindSpine predBody
  (satBinder, cmpFun, cmpArgs) <- case (satBinds, cmpTail) of
    ([AstBind binder satRhs], AstApp fun args) -> do
      assert "saturation is a single int-number constructor field"
        (case satRhs of
          AstConRhs _ _ [AstLitArg (NumberLiteral "int" _)] _ -> True
          _ -> False)
      pure (binder, fun, args)
    _ -> fail "predicate body must allocate one saturation thunk before its comparison call"
  assert "comparison consumes dictionary, formal then saturation in source order"
    (isGlobalRef cmpFun && case cmpArgs of
      [AstVar dict, AstVar argument, AstVar saturation] ->
        isGlobalRef dict && argument == formal && saturation == binderIdent satBinder
      _ -> False)
  assert "predicate returns the comparison result with no local Bool split"
    (null (collectCases predBody))
  let (topBinds, topTail) = unwindSpine body
  listBody <- case (topBinds, topTail) of
    ([AstBind binder (AstClosure "updatable" "current" [] [] cbody _ _)], AstApp lenFun lenArgs) -> do
      assert "take-list consumer applies length to a dictionary and the take-list thunk"
        (isGlobalRef lenFun && case lenArgs of
          [AstVar dict, AstVar takeList] -> isGlobalRef dict && takeList == binderIdent binder
          _ -> False)
      pure cbody
    _ -> fail "cgrun009 body must bind the take-list thunk before its length call"
  let (spineBinds, spineTail) = unwindSpine listBody
  (takeFun, takeArgs) <- case spineTail of
    AstApp fun args -> pure (fun, args)
    _ -> fail "take-list body must end in the takeWhile application"
  assert "takeWhile consumes the predicate then the given list in source order"
    (isGlobalRef takeFun && length spineBinds == 19 && case (takeArgs, allButLastBind spineBinds) of
      ([AstVar predicate, AstVar given], consCells) ->
        predicate == predIdent && not (null consCells)
          && case lastBind consCells of
            Just cell -> given == binderIdent (bindBinder cell)
            Nothing -> False
      _ -> False)
  assert "predicate binding closes the operand spine after the list cells"
    (not (null spineBinds) && case lastBind spineBinds of
      Just (AstBind binder rhs) -> binderIdent binder == predIdent
        && case rhs of AstClosure _ _ [] [_] _ _ _ -> True; _ -> False
      _ -> False)
  assert "list spine cells are constructor allocations, never nested calls"
    (all isConsCell (allButLastBind spineBinds))
  let apps = collectApps body
      appFuns = [fun | AstApp fun _ <- apps]
  assert "body performs exactly the length, takeWhile and comparison calls"
    (length apps == 3 && all isGlobalRef appFuns)
  assert "predicate is consumed once as a call argument, never as a direct callee"
    (length [() | AstApp _ args <- apps, AstVar value <- args, value == predIdent] == 1
      && all (/= predIdent) appFuns)
  assert "Int operand saturations are the nine list elements plus the comparison bound"
    (sort (intSaturationValues body) == ["1","2","3","4","5","6","6","7","8","9"])
  -- Root diagnosis (walkRhs dropped closure formals, fixed): the nested
  -- inventory traversal lost formal x inside the predicate, even though
  -- the use checker sees it. With formals threaded, both derivations
  -- accept the body with no members; the wrapped twin below distinguishes
  -- this bug (it passed through checkBindingUse all along).
  (envGroups, envs) <- either fail pure (deriveLocalClosureEnvironments body)
  assert "009 body carries no recursive static groups" (null envGroups)
  predEnv <- case [env | env <- envs, localClosureIdentity env == predIdent] of
    [one] -> pure one
    _ -> fail "cgrun009 predicate lacks a unique closure environment"
  assert "predicate closure environment is empty: closed, no captures"
    (localClosureSourceCaptures predEnv == []
      && localClosureCaptureMap predEnv == []
      && localClosurePhysicalCaptures predEnv == [])
  bodyGroups <- either fail pure (analyzeLocalFunctionGroups body)
  assert "group analysis accepts the closed predicate with no members"
    (null bodyGroups)
  case analyzeLocalFunctionGroupsIn [(formal, lifted)] predBody of
    Right nestedGroups ->
      assert "predicate body is well-formed given its formal" (null nestedGroups)
    Left msg -> fail ("predicate body should accept its formal in scope: " ++ msg)
  let probeExt = AstIdent BindingEntity (Just "probe-unit") (Just "Probe") "v" "ext" Nothing Nothing
      wrapped = AstLet False [predBind] (AstApp probeExt [])
  -- The wrapped closure must agree with the sub-scope check above: both
  -- exercise the same predicate body with the formal in scope. A split
  -- verdict here would localize the body-level refusal precisely.
  case analyzeLocalFunctionGroups wrapped of
    Right wrappedGroups ->
      assert "nested formal-bearing closure needs no group even without use sites"
        (null wrappedGroups)
    Left msg -> fail ("wrapped predicate should stay group-free: " ++ msg)
  -- Closed-function-value lane: the lexical plan admits the predicate
  -- bind with no row, discovery names exactly the predicate, and the
  -- Info/member derivations cover it with an empty physical environment.
  -- The take-list thunk keeps the single entry row; the predicate body is
  -- covered by anchored member rows (none needed for its straight-line
  -- saturation plus comparison call).
  takeThunk009 <- case topBinds of
    [AstBind takeBind _] -> pure (binderIdent takeBind)
    _ -> fail "cgrun009 body must bind exactly the take-list thunk at top level"
  lexicalPlan009 <- either fail pure (analyzeLexicalThunkPlan doc ownerKey)
  assert "lexical plan covers only the take-list thunk, never the predicate"
    (map thunkLocal (lexicalThunks lexicalPlan009) == [takeThunk009])
  let valueFns009 = docClosedValueFunctions body
  assert "exactly the predicate is discovered as a closed function value"
    (map (localFunctionIdentity . snd) valueFns009 == [predIdent]
      && all (null . localFunctionSourceCaptures . snd) valueFns009)
  entryRows009 <- either fail pure (deriveLexicalInfos doc ownerKey 0)
  functionRows009 <- either fail pure (deriveLocalFunctionInfos doc ownerKey 0 entryRows009)
  predRow009 <- case functionRows009 of
    [one] -> pure one
    _ -> fail "cgrun009 must derive exactly one local-function row"
  assert "predicate row carries one lifted formal and an empty environment"
    (lfiIdentity predRow009 == predIdent
      && lfiFormalArity predRow009 == 1
      && lfiFormalReps predRow009 == ["lifted"]
      && lfiResultReps predRow009 == ["lifted"]
      && lfiSourceCaptures predRow009 == []
      && lfiCaptureMap predRow009 == []
      && lfiPhysicalCaptures predRow009 == []
      && (lfiIncomingW predRow009, lfiIncomingR predRow009) == (0, 1))
  (fullRows009, fullFunctions009) <- either fail pure (deriveLexicalInfosWithMembers doc ownerKey 0)
  assert "member slice covers the predicate with no member rows"
    (fullFunctions009 == functionRows009
      && all ((/= Just predIdent) . lexicalInfoFunction) fullRows009
      && length fullRows009 == length entryRows009)
  putStrLn "ModuleLocalFunctionPlanCheck: cgrun009 predicate shape controls passed"

-- | Synthetic acceptance/refusal twins for the predicate Bool/application
-- family: closed and capturing single-argument predicates returning a
-- lifted comparison result. Built from bare IR terms, never source text;
-- refusals are observed, never reworded.
predicateFamilyControls :: IO ()
predicateFamilyControls = do
  let local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
      binder ident = AstBinder ident [AstRep "lifted"] Nothing
      closure captures argument body = AstClosure "reentrant" "dont-care" captures [binder argument]
        body (Just [AstRep "lifted"]) Nothing
      global name = AstIdent BindingEntity (Just "u") (Just "M") "v" name Nothing Nothing
      dict = global "dict"
      cmpF = global "cmp"
      extF = global "ext"
      con ident = AstConRhs "current" ident [] Nothing
      predicate name ordinal formal body =
        AstBind (binder (local name ordinal)) (closure [] formal body)
  -- A formal-bearing closure with a bare application body stays accepted
  -- in a non-recursive let: the inner let tail using the formal is the
  -- exact trigger the cgrun009 refusal pins above.
  let bareP = local "bare" 70
      bareX = local "bareX" 71
      bare = AstLet False [AstBind (binder bareP)
        (closure [] bareX (AstApp extF [AstVar bareX]))]
        (AstApp extF [])
  case analyzeLocalFunctionGroups bare of
    Right bareGroups ->
      assert "bare-app predicate body needs no allocating scope" (null bareGroups)
    Left msg -> fail ("bare-app predicate should stay accepted: " ++ msg)
  -- Closed predicate with a saturated direct call: the static arity-one
  -- shape with an empty environment.
  let p = local "pred" 0
      x = local "x" 1
      datum = local "datum" 2
      closed = AstLet False [AstBind (binder datum) (con datum)]
        (AstLet True [predicate "pred" 0 x (AstApp cmpF [AstVar dict, AstVar x])]
          (AstApp p [AstVar datum]))
  (closedGroups, _) <- either fail pure (deriveLocalClosureEnvironments closed)
  closedFn <- case concatMap localFunctionGroupMembers closedGroups of
    [one] -> pure one
    _ -> fail "closed predicate group is missing its unique member"
  assert "closed predicate derives one static member with an empty environment"
    (length closedGroups == 1 && localFunctionIdentity closedFn == p
      && length (localFunctionArgs closedFn) == 1
      && localFunctionSourceCaptures closedFn == []
      && localFunctionPhysicalCaptures closedFn == []
      && localFunctionCaptureMap closedFn == [])
  (closedMapping, closedPhysical) <- either fail pure
    (lowerKnownCaptureList (concatMap localFunctionGroupMembers closedGroups) [(datum, lifted)] [p])
  assert "closed predicate call environment is empty"
    (closedMapping == [LocalFunctionCapture p []] && closedPhysical == [])
  -- The 009 use shape at recursive scope: passing the predicate as an
  -- ordinary call argument escapes and refuses.
  let escape = AstLet False [AstBind (binder datum) (con datum)]
        (AstLet True [predicate "pred" 10 x (AstApp cmpF [AstVar dict, AstVar x])]
          (AstApp extF [AstVar (local "pred" 10), AstVar datum]))
  assert "predicate passed as a call argument escapes and refuses" (isLeft (deriveLocalClosureEnvironments escape))
  -- Partial application of the predicate refuses on arity.
  let partial = AstLet False [AstBind (binder datum) (con datum)]
        (AstLet True [predicate "pred" 20 x (AstApp cmpF [AstVar dict, AstVar x])]
          (AstApp (local "pred" 20) []))
  assert "partial predicate call refuses" (isLeft (deriveLocalClosureEnvironments partial))
  -- Capturing predicate: one lifted data capture lands in the physical
  -- environment in source order.
  let sat = local "sat" 30
      px = local "px" 31
      capturing = AstLet False [AstBind (binder sat) (con sat)]
        (AstLet True [AstBind (binder (local "pred" 32))
          (closure [sat] px (AstApp cmpF [AstVar dict, AstVar sat]))]
          (AstApp (local "pred" 32) [AstVar sat]))
  (capturingGroups, _) <- either fail pure (deriveLocalClosureEnvironments capturing)
  capturingFn <- case concatMap localFunctionGroupMembers capturingGroups of
    [one] -> pure one
    _ -> fail "capturing predicate group is missing its unique member"
  assert "capturing predicate retains its Int operand in the physical environment"
    (localFunctionSourceCaptures capturingFn == [sat]
      && localFunctionPhysicalCaptures capturingFn == [sat]
      && localFunctionCaptureMap capturingFn == [LocalFunctionCapture sat [sat]])
  -- A nullary closure is not a function and refuses recursive position.
  let thunk = local "thunk" 40
      nullary = AstLet True [AstBind (binder thunk)
        (AstClosure "reentrant" "dont-care" [] [] (AstApp cmpF [AstVar dict]) (Just [AstRep "lifted"]) Nothing)]
        (AstApp extF [AstVar datum])
  assert "nullary closure refuses recursive function position" (isLeft (deriveLocalClosureEnvironments nullary))
  -- A body dependency that is neither a formal nor a capture refuses.
  let missing = local "missing" 50
      mx = local "mx" 51
      uncaptured = AstLet False [AstBind (binder datum) (con datum)]
        (AstLet True [predicate "pred" 52 mx (AstApp cmpF [AstVar dict, AstVar missing])]
          (AstApp (local "pred" 52) [AstVar datum]))
  assert "predicate body with an uncaptured local dependency refuses"
    (isLeft (deriveLocalClosureEnvironments uncaptured))
  -- Two predicates sharing one saturation each resolve that operand.
  let shared = local "shared" 60
      ax = local "ax" 61
      bx = local "bx" 62
      both = AstLet False [AstBind (binder shared) (con shared)]
        (AstLet True
          [ AstBind (binder (local "pa" 63)) (closure [shared] ax (AstApp cmpF [AstVar dict, AstVar shared]))
          , AstBind (binder (local "pb" 64)) (closure [shared] bx (AstApp cmpF [AstVar dict, AstVar shared]))]
          (AstApp (local "pa" 63) [AstVar shared]))
  (sharedGroups, _) <- either fail pure (deriveLocalClosureEnvironments both)
  let sharedMembers = concatMap localFunctionGroupMembers sharedGroups
  (toA, physA) <- either fail pure
    (lowerKnownCaptureList sharedMembers [(shared, lifted)] [local "pa" 63])
  (toB, physB) <- either fail pure
    (lowerKnownCaptureList sharedMembers [(shared, lifted)] [local "pb" 64])
  assert "shared Int operand resolves per predicate call environment"
    (map physicalCaptureIdentities toA == [[shared]] && physA == [shared]
      && map physicalCaptureIdentities toB == [[shared]] && physB == [shared])
  assert "shared operand missing from the allocating scope refuses"
    (isLeft (lowerKnownCaptureList sharedMembers [] [local "pa" 63]))
  -- A non-current cost centre never becomes a function value, even when
  -- every other field matches the closed shape. Profiling and CAF
  -- semantics stay out of the value lane.
  let cafP = local "cafPred" 72
      cafX = local "cafX" 73
      cafDatum = local "cafDatum" 74
      cafShaped = AstBind (binder cafP)
        (AstClosure "reentrant" "caf" [] [binder cafX]
          (AstApp cmpF [AstVar dict, AstVar cafX]) (Just [AstRep "lifted"]) Nothing)
      cafSource = AstLet False [AstBind (binder cafDatum) (con cafDatum)]
        (AstLet False [cafShaped] (AstApp extF [AstVar cafDatum]))
  assert "non-current cost centre never becomes a function value"
    (closedFunctionValue cafShaped == Nothing
      && null (docClosedValueFunctions cafSource))
  putStrLn "ModuleLocalFunctionPlanCheck: predicate Bool/application family controls passed"

sourceMainSat009 :: AstDoc -> IO (AstIdent, AstExpr)
sourceMainSat009 doc = case
  [(binderIdent binder, body)
  | AstBindGroup _ binds <- astItems doc
  , AstBind binder AstClosure{closureBody=body} <- binds
  , identUnit (binderIdent binder) == Just (astUnit doc)
  , identModule (binderIdent binder) == Just (astModule doc)
  , identName (binderIdent binder) == "main_sat"] of
  [(owner, body)] -> pure (owner, body)
  _ -> fail "cgrun009 source must declare one exact owned main_sat entry"

isGlobalRef :: AstIdent -> Bool
isGlobalRef ident = identUnit ident /= Nothing && identModule ident /= Nothing

isConsCell :: AstBind -> Bool
isConsCell (AstBind _ (AstConRhs _ _ _ _)) = True
isConsCell _ = False

bindBinder :: AstBind -> AstBinder
bindBinder (AstBind binder _) = binder

unwindSpine :: AstExpr -> ([AstBind], AstExpr)
unwindSpine (AstLet False binds rest) =
  let (later, tail_) = unwindSpine rest in (binds ++ later, tail_)
unwindSpine other = ([], other)

collectBinds :: AstExpr -> [AstBind]
collectBinds = go
  where
    go (AstApp _ _) = []
    go (AstLit _) = []
    go (AstCon _ _ _) = []
    go (AstOp _ _ _ _) = []
    go (AstCase scrut _ _ alts) = go scrut ++ concat [go branch | AstAlt _ _ branch <- alts]
    go (AstLet _ binds rest) = binds ++ concatMap goBind binds ++ go rest
    go (AstLetNoEscape _ binds rest) = binds ++ concatMap goBind binds ++ go rest
    go (AstTick _ body) = go body
    goBind (AstBind _ rhs) = case rhs of
      AstClosure _ _ _ _ body _ _ -> go body
      AstConRhs _ _ _ _ -> []

collectApps :: AstExpr -> [AstExpr]
collectApps = go
  where
    go app@(AstApp _ _) = [app]
    go (AstLit _) = []
    go (AstCon _ _ _) = []
    go (AstOp _ _ _ _) = []
    go (AstCase scrut _ _ alts) = go scrut ++ concat [go branch | AstAlt _ _ branch <- alts]
    go (AstLet _ binds rest) = concatMap goBind binds ++ go rest
    go (AstLetNoEscape _ binds rest) = concatMap goBind binds ++ go rest
    go (AstTick _ body) = go body
    goBind (AstBind _ rhs) = case rhs of
      AstClosure _ _ _ _ body _ _ -> go body
      AstConRhs _ _ _ _ -> []

collectCases :: AstExpr -> [AstExpr]
collectCases = go
  where
    go app@(AstCase scrut _ _ alts) = app : (go scrut ++ concat [go branch | AstAlt _ _ branch <- alts])
    go (AstApp _ _) = []
    go (AstLit _) = []
    go (AstCon _ _ _) = []
    go (AstOp _ _ _ _) = []
    go (AstLet _ binds rest) = concatMap goBind binds ++ go rest
    go (AstLetNoEscape _ binds rest) = concatMap goBind binds ++ go rest
    go (AstTick _ body) = go body
    goBind (AstBind _ rhs) = case rhs of
      AstClosure _ _ _ _ body _ _ -> go body
      AstConRhs _ _ _ _ -> []

intSaturationValues :: AstExpr -> [String]
intSaturationValues expression =
  [value | AstBind _ rhs <- collectBinds expression
  , AstConRhs _ _ [AstLitArg (NumberLiteral "int" value)] _ <- [rhs]]

ownerToIdentity :: AstIdent -> Maybe LM.Identity
ownerToIdentity (AstIdent BindingEntity (Just u) (Just m) "v" name parent ordinal)
  | not (null u), not (null m), not (null name)
  , maybe True (\x -> x >= 0 && x <= 2147483647) ordinal =
      Just (LM.Identity "binding" u m name "v" (fmap fromInteger ordinal) parent)
ownerToIdentity _ = Nothing

sourceMainSat :: AstDoc -> IO (AstIdent, AstExpr)
sourceMainSat doc = case
  [(binderIdent binder, body)
  | AstBindGroup _ binds <- astItems doc
  , AstBind binder AstClosure{closureBody=body} <- binds
  , identUnit (binderIdent binder) == Just (astUnit doc)
  , identModule (binderIdent binder) == Just (astModule doc)
  , identName (binderIdent binder) == "main_sat"] of
  [(owner, body)] -> pure (owner, body)
  _ -> fail "cgrun008 source must declare one exact owned main_sat entry"

bodyFor :: AstIdent -> AstDoc -> Either String AstExpr
bodyFor wanted doc = case
  [body
  | AstBindGroup _ binds <- astItems doc
  , AstBind binder AstClosure{closureBody=body} <- binds
  , binderIdent binder == wanted] of
  [body] -> Right body
  _ -> Left "mutated source lost its unique owner body"

mutateOwner :: AstIdent -> (AstExpr -> AstExpr) -> AstDoc -> AstDoc
mutateOwner wanted change doc = doc
  { astItems = map item (astItems doc) }
  where
    item (AstBindGroup recursive binds) = AstBindGroup recursive (map binding binds)
    item other = other
    binding (AstBind binder (AstClosure update ccs capList args body reps dead))
      | binderIdent binder == wanted = AstBind binder
          (AstClosure update ccs capList args (rewriteExpr change body) reps dead)
    binding other = other

editBinding :: AstIdent -> (AstRhs -> AstRhs) -> AstExpr -> AstExpr
editBinding wanted edit = rewriteExpr change
  where
    change (AstLet recursive binds body) = AstLet recursive (map editOne binds) body
    change other = other
    editOne (AstBind binder rhs)
      | binderIdent binder == wanted = AstBind binder (edit rhs)
    editOne other = other

rewriteExpr :: (AstExpr -> AstExpr) -> AstExpr -> AstExpr
rewriteExpr change expression = change (case expression of
  AstApp fun args -> AstApp fun args
  AstLit literal -> AstLit literal
  AstCon con args reps -> AstCon con args reps
  AstOp operation args reps target -> AstOp operation args reps target
  AstCase scrut binder typ alts -> AstCase (rewriteExpr change scrut) binder typ
    [AstAlt con fields (rewriteExpr change body) | AstAlt con fields body <- alts]
  AstLet recursive binds body -> AstLet recursive (map rewriteBinding binds) (rewriteExpr change body)
  AstLetNoEscape recursive binds body -> AstLetNoEscape recursive (map rewriteBinding binds) (rewriteExpr change body)
  AstTick tick body -> AstTick tick (rewriteExpr change body))
  where
    rewriteBinding (AstBind binder (AstClosure update ccs capList args body reps dead)) =
      AstBind binder (AstClosure update ccs capList args (rewriteExpr change body) reps dead)
    rewriteBinding binding = binding

removeClosureCapture :: AstIdent -> AstRhs -> AstRhs
removeClosureCapture missing (AstClosure update ccs capList args body reps dead) =
  AstClosure update ccs (filter (/=missing) capList) args body reps dead
removeClosureCapture _ rhs = rhs

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

-- Note [INV-QUAL-004 Strict totality]
-- 'indexFunction', 'lastBind' and 'allButLastBind' are the total
-- replacements for the partial ('!!'), 'last' and 'init' at the
-- cgrun008 function-index and cgrun009 spine gates above: identical
-- on in-range/non-empty inputs, fail-closed ('Nothing'/'[]') outside
-- instead of crashing.
indexFunction :: [a] -> Int -> Maybe a
indexFunction xs n = go n xs
  where
    go !_ [] = Nothing
    go !k (y : ys)
      | k == 0 = Just y
      | k > 0 = go (k - 1) ys
      | otherwise = Nothing

lastBind :: [a] -> Maybe a
lastBind [] = Nothing
lastBind [x] = Just x
lastBind (_ : xs) = lastBind xs

allButLastBind :: [a] -> [a]
allButLastBind [] = []
allButLastBind [_] = []
allButLastBind (x : xs) = x : allButLastBind xs
