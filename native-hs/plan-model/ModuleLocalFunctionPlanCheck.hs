-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Source-derived recursive local-function conversion for upstream cgrun008.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, nub)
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

  let outer = localFunctionIdentity (functions !! 0)
      inner = localFunctionIdentity (functions !! 1)
      missing = case localFunctionPhysicalCaptures (functions !! 1) of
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
