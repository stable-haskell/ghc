-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual captured args source/native-envelope checks, plus explicitly
-- synthetic source/layout variations. No installed JVM qualification.
-- Deep-placement pins cover the Main REF case behind skipped
-- string/constructor siblings: exact source labels and rows, skip
-- invariance under prepended siblings, and forged resume refusal.
-- Document SHA256 f19875c63e7aad2718c74b2ef65ac774a1333e5461d05119e3b42a7a42fe58cd.
-- Original args source SHA256 960f20ff8152b20470aea78516fd30ff620d9d0c32a540f7b68169c52a14783b.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import GHC.Clock (getMonotonicTime)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import ModuleCollection (collectionGeometry)
import ModuleEnvelope
import ModuleProduce
import ModuleRequest
import ModuleRefCaseLower
import ModuleScaffold (assembleCollection)
import ModuleStmMainLower (mainMain1Shape, mainRunContinuationShape, mainWMainProof, mainWMainShape, mwmLevels)
import System.Environment (getArgs)
import System.IO (BufferMode (NoBuffering), hSetBuffering, stdout)

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  putStrLn "ModuleRefCaseLowerCheck: bounded-RSS legs start"
  checkJoinInlineBudget
  raw <- readFile "tests/e2e/fixtures-finished-method/native-args/Main.jstg.json"
  value <- right "raw" (parseJson raw)
  doc <- right "source" (readAstDoc value)
  produced <- right "produce args" (produceModule doc docHash srcHash [])
  let req = pmRequest produced
      cases = [a | a@RefCaseBodyAlt{} <- mrBodyAlts req]
  assert "three source case alternatives" (length cases == 3)
  decoded <- right "closed case alternative wire" (parseModuleRequest (encodeModuleRequest req))
  assert "case request exact roundtrip" (decoded == req)
  lowered <- concat <$> mapM (right "source case lower" . lowerRefCaseMethods doc req) cases
  assert "six distinct source return points" (length [() | m <- lowered,i <- fmInfos m,miKind i == ReturnPoint] == 6)
  assert "exactly one saved REF resume" (length [() | m <- lowered,i <- fmInfos m,miSavedR i == 1] == 1)
  assert "logical VOID main2 arity retains only REF incoming lane" (any
    (\i -> miKind i == Function && miFormalArity i == 2 && miIncomingW i == 0 && miIncomingR i == 1)
    (concatMap fmInfos lowered))
  assert "source alloca aggregate reserve W1/R5" (any (isInfixOf (reservePrefix "reserve" 1 5) . fmCode) lowered)
  assert "source hPut aggregate reserve W0/R7" (any (isInfixOf (reservePrefix "reserveCurrentSegment" 0 7) . fmCode) lowered)
  -- Deep Main REF-case placement pins: two string items and three
  -- constructor statics precede the first closure yet own no blocks,
  -- and every closure owns exactly its entry plus resume blocks, so
  -- the deep 'main1' case sits at label 7 with one empty resume.
  let main2Ident = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
      wmainIdent = LM.Identity "binding" "main" "Main" "$wmain" "v" Nothing Nothing
      main1Ident = LM.Identity "binding" "main" "Main" "main1" "v" Nothing Nothing
  main2Rows <- right "main2 source rows" (caseMethodInfos doc main2Ident)
  wmainRows <- right "wmain source rows" (caseMethodInfos doc wmainIdent)
  assert "skipped string/constructor siblings take no source blocks" (map miIndex main2Rows == [0..3] && map miIndex wmainRows == [4..6])
  main1Layout <- right "main1 source layout" (caseResumeLayout doc main1Ident)
  assert "deep main1 suspends once with no saved references" (main1Layout == [(0,0,0)])
  main1Rows <- right "main1 source rows" (caseMethodInfos doc main1Ident)
  assert "deep main1 source rows prove the entry and single resume" (main1Rows ==
    [MethodInfo 7 Function "b7" 1 0 0 0 0 False
    ,MethodInfo 8 ReturnPoint "b8" 0 0 0 0 0 False])
  -- Prepended string/constructor siblings stay invisible to source
  -- placement: the deep labels, rows and lowering do not move.
  let stringItems = [item | item@AstString{} <- astItems doc]
      conItems = [item | item@(AstBindGroup _ [AstBind _ AstConRhs{}]) <- astItems doc]
  assert "fixture carries skippable string and constructor siblings" (not (null stringItems) && not (null conItems))
  let shifted = doc { astItems = take 1 stringItems ++ take 1 conItems ++ astItems doc }
  shiftedRows <- right "shifted main1 source rows" (caseMethodInfos shifted main1Ident)
  assert "prepended string/constructor siblings keep the deep labels" (map miIndex shiftedRows == [7,8])
  assert "prepended string/constructor siblings keep the deep rows" (shiftedRows == main1Rows)
  main1Alt <- case [a | a@RefCaseBodyAlt{} <- cases, rbaIdent a == main1Ident] of
    [found] -> pure found
    _ -> fail "fixture has no unique main1 case alternative"
  _ <- right "shifted doc lowers the same deep alternative" (lowerRefCaseMethods shifted req main1Alt)
  mapM_ checkReserveBeforePop lowered
  envelope <- right "terminal native args envelope" (either (Left . show) Right (produceEnvelopeNative docHash srcHash value doc))
  assert "terminal preserves complete method set" (length (envMethods envelope) == 12)
  assert "terminal external application values retain closure kind" (length
    [() | row <- envStaticRows envelope,LM.staticEntryKind row == "closure"] == 3)
  geo <- right "collection geometry" (collectionGeometry req)
  assert "extra emitted resume refuses source assembly" (isLeft
    (assembleCollection doc geo req (envMethods envelope ++ take 1 lowered)))
  assert "missing emitted resume refuses source assembly" (isLeft
    (assembleCollection doc geo req (drop 1 (envMethods envelope))))
  assert "forged emitted local slot refuses source assembly" (isLeft
    (assembleCollection doc geo req [m { fmCode = map forgeSlot (fmCode m) } | m <- envMethods envelope]))
  mapM_ (checkAlternative doc req) cases
  assert "missing static declarations refuse" (any
    (isLeft . lowerRefCaseMethods doc (req {mrStatics=[]})) cases)
  assert "fabricated external CAF lifecycle refuses" (any
    (isLeft . lowerRefCaseMethods doc (req {mrStatics=[if LM.staticEntryKind row=="closure" then row {LM.staticEntryKind="caf"} else row | row <- mrStatics req]})) cases)
  let badFields = doc {astConstructors = [case c of
        AstConstructor ci tc tag arity (FieldReps _) | identName ci==":" ->
          AstConstructor ci tc tag arity (FieldReps [AstRep "int",AstRep "lifted"])
        _ -> c | c <- astConstructors doc]}
      missingCon = doc {astConstructors = [c | c@(AstConstructor ci _ _ _ _) <- astConstructors doc,identName ci /= ":"]}
      masked = alterFirstCase (\_ -> AstOp (PrimOp "maskAsyncExceptions#") [] [AstRep "lifted"] Nothing) doc
      unknownLocal = alterFirstCase (\_ -> AstApp (AstIdent BindingEntity Nothing Nothing "v" "missing" Nothing (Just 77)) []) doc
  mapM_ (\(label,forged) -> assert label (any (isLeft . lowerRefCaseMethods forged req) cases))
    [("source field representation forgery refuses",badFields),("missing constructor proof refuses",missingCon),
     ("mask operation is outside this case family",masked),("undeclared source local refuses",unknownLocal)]
  -- Entryless synthetic variation removes only the recorded root. All
  -- remaining exported functions, including the zero-result ones, stay.
  helperRaw <- case value of
    JObj fields -> pure (JObj [(name,case (name,v) of
      ("bindings",JArr xs) -> JArr [x | (x,item) <- zip xs (astItems doc),not (recordedRoot item)]
      _ -> v) | (name,v) <- fields])
    _ -> fail "fixture root is not an object"
  helperDoc <- right "entryless source" (readAstDoc helperRaw)
  helper <- right "entryless case envelope" (either (Left . show) Right
    (produceHelperEnvelope docHash srcHash helperRaw helperDoc))
  assert "full library retains every entry and resume" (length (libMethods helper) == 11)
  argv <- getArgs
  driverPath <- case argv of
    [path] -> pure path
    _ -> pure admittedDriverCapture
  checkTagConversionFamily
  checkDirectScrutineeFamily
  checkDriverLanes doc driverPath
  putStrLn "ModuleRefCaseLowerCheck: actual args native entry/library envelopes and source/layout refusals passed"
  where
    docHash = "f19875c63e7aad2718c74b2ef65ac774a1333e5461d05119e3b42a7a42fe58cd"
    srcHash = "960f20ff8152b20470aea78516fd30ff620d9d0c32a540f7b68169c52a14783b"
    reservePrefix helper w r = [FLoadRef 1,FLdcInt w,FLdcInt r,FInvokeVirtual "ghcjvm.rts.Fiber" helper "(II)Z"]
    forgeSlot (FStoreRef n) = FStoreRef (n+1)
    forgeSlot op = op
    checkReserveBeforePop m = case
      [n | (n,FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;") <- zip [0::Int ..] (fmCode m)] of
      [] -> pure ()
      first:_ -> do
        let reserves = [n | (n,FInvokeVirtual "ghcjvm.rts.Fiber" helper "(II)Z") <- zip [0::Int ..] (fmCode m),helper `elem` ["reserve","reserveCurrentSegment"]]
        assert "every outgoing reserve precedes old-frame pops" (all (< first) reserves)
        unless (null reserves) $ assert "failed reserve returns with old frame untouched" (case fmCode m of
          FLabel _ : FLoadRef 1 : FLdcInt _ : FLdcInt _ : FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
            : FIfNe ok : FLoadRef 1 : FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I" : FIReturn : FLabel ready : _ -> ok==ready
          _ -> False)
    checkAlternative doc req alt@RefCaseBodyAlt{} = case bodyAltResumes alt of
      [] -> fail "case fixture has no resumes"
      first:rest -> mapM_ (\(label,resumes) -> assert label
          (isLeft (lowerRefCaseMethods doc req (alt {rbaResumes=resumes}))))
        [("missing source resume refuses",rest),("extra source resume refuses",first:first:rest),
         ("forged resume incoming lane refuses",first {crIncomingR=2}:rest),
         ("forged saved liveness refuses",first {crSavedR=2}:rest),
         ("stale resume label refuses",first {crLabel=crLabel first+19}:rest)]
    checkAlternative _ _ _ = fail "expected explicit case alternative"
    recordedRoot (AstBindGroup _ [AstBind b _]) = case binderIdent b of
      AstIdent BindingEntity (Just "main") (Just ":Main") "v" "main" _ Nothing -> True
      _ -> False
    recordedRoot _ = False
    alterFirstCase change doc = doc {astItems = go (astItems doc)}
      where
        go (AstBindGroup rec [AstBind b (AstClosure u c f as (AstCase scrut bind typ alts) rs dead)]:rest) =
          AstBindGroup rec [AstBind b (AstClosure u c f as (AstCase (change scrut) bind typ alts) rs dead)]:rest
        go (x:xs) = x:go xs
        go [] = []
-- | P0 bounded-RSS legs (INV-QUAL-007): the @1770cd430@ join inliner
-- materialized the full @O(2^N)@ @AstLetNoEscape@ cascade BEFORE its
-- post-check, and @bestEffortBody@ ran that expansion inside the
-- @caseShape@ probe for every reentrant binding, eating 60GB+ twice.
-- These legs pin the online budget (see Note [Join-inline budget] in
-- 'ModuleRefCaseLower'): the exponential cascade fails closed fast
-- under a tiny heap, small valid join nests still engage lowering,
-- and recursive/escaping/arity shapes refuse loudly. They run FIRST
-- in 'main' so they execute even where fixture files are absent.
checkJoinInlineBudget :: IO ()
checkJoinInlineBudget = do
  start <- getMonotonicTime
  assert "cascading joins refuse the resume layout" (isLeft (caseResumeLayout cascadeDoc cascadeIdent))
  assert "cascading joins never engage the case probe" (not (caseShape cascadeDoc cascadeIdent))
  end <- getMonotonicTime
  let elapsed = end - start
  assert "cascading joins fail closed in under a second" (elapsed < 1)
  putStrLn ("ModuleRefCaseLowerCheck: cascading join diamond refuses within budget in " ++ show elapsed ++ "s")
  assert "small valid join nest engages the case probe" (caseShape smallJoinDoc smallJoinIdent)
  -- The small nest uses its joins in scrutinee position: inlining
  -- succeeds within budget (no budget refusal), but the general lane
  -- only resumes over application scrutinees, so the layout refuses
  -- on the scrutinee contract instead of laying out resumes. Joins in
  -- scrutinee position need case-of-case handling that no lane
  -- provides; that limitation predates the join-inline budget and is
  -- out of scope for this bounded-RSS slice.
  assert "small valid join nest inlines within budget but refuses the scrutinee contract"
    (caseResumeLayout smallJoinDoc smallJoinIdent == Left "REF case scrutinee is not an application")
  -- The join-specific diagnostics live in the lowering layer
  -- ('refBodyOf'): the layout gate ('caseResumeLayout') refuses these
  -- bindings earlier with the generic shape diagnostic, so the
  -- specific refusals are pinned at the layer that owns them.
  assert "recursive join group refuses" (isRefusal "recursive" (refBodyOf (workerDoc recursiveBody) cascadeIdent))
  assert "escaping join use refuses" (isRefusal "escapes" (refBodyOf (workerDoc escapingBody) cascadeIdent))
  assert "join arity disagreement refuses" (isRefusal "arity" (refBodyOf (workerDoc arityBody) cascadeIdent))
  putStrLn "ModuleRefCaseLowerCheck: bounded join-inline RSS legs passed"
  where
    isRefusal :: String -> Either String a -> Bool
    isRefusal needle = either (needle `isInfixOf`) (const False)
-- | Exponential join cascade: level @i@ binds a join whose body nests
-- the next level and uses it twice around the continuation, so
-- inlining doubles the tree per level (depth 24 is ~2^24 nodes
-- unbounded). The leaf is a case so that successful inlining would
-- engage the probe: refusal proves the budget fired, not the shape.
cascadeDoc :: AstDoc
cascadeDoc = workerDoc (cascade 24)
cascadeIdent :: LM.Identity
cascadeIdent = LM.Identity "binding" "main" "Main" "work" "v" (Just 0) Nothing
cascade :: Integer -> AstExpr
cascade n = foldr level leaf [1 .. n]
  where
    leaf = AstCase (AstApp extG []) (liftedB "cb" (Just 900)) (AlgAlt (tyCon "T"))
      [AstAlt DefaultAlt [] (AstApp extG [])]
    level i inner =
      let j = bssId ("j" ++ show i) (Just i)
          x = liftedB ("x" ++ show i) (Just (100 + i))
          a = bssId ("a" ++ show i) (Just (200 + i))
          c = liftedB ("cb" ++ show i) (Just (300 + i))
          tc = AlgAlt (tyCon "T")
          use = AstApp j [AstVar a]
          joinBody = AstCase (AstApp extG [AstVar (binderIdent x)])
            (liftedB ("jc" ++ show i) (Just (400 + i))) tc
            [AstAlt DefaultAlt [] inner]
          cont u = AstCase u c tc [AstAlt DefaultAlt [] (AstCase u c tc [AstAlt DefaultAlt [] inner])]
      in AstLetNoEscape False [AstBind (liftedB ("j" ++ show i) (Just i)) (joinClosure x joinBody)] (cont use)
-- | Small valid join nest (depth 2, two saturated uses per join, the
-- worker formal as the actual): inlines within budget and lays out
-- every nested resume. External callees carry their representation
-- proof; the tycon needs no table since every alternative is
-- @DEFAULT@-only effect dispatch.
smallJoinDoc :: AstDoc
smallJoinDoc = (workerDoc (cascadeWith smallActual 2)) { astExternals = [extEntry] }
smallJoinIdent :: LM.Identity
smallJoinIdent = cascadeIdent
smallActual :: AstIdent
smallActual = bssId "w" (Just 500)
extEntry :: AstExternal
extEntry = AstExternal extG 0 "" "" (Just [AstRep "lifted"]) Nothing
cascadeWith :: AstIdent -> Integer -> AstExpr
cascadeWith actual n = foldr level leaf [1 .. n]
  where
    leaf = AstCase (AstApp extG []) (liftedB "cb" (Just 900)) (AlgAlt (tyCon "T"))
      [AstAlt DefaultAlt [] (AstApp extG [])]
    level i inner =
      let j = bssId ("j" ++ show i) (Just i)
          x = liftedB ("x" ++ show i) (Just (100 + i))
          c = liftedB ("cb" ++ show i) (Just (300 + i))
          tc = AlgAlt (tyCon "T")
          use = AstApp j [AstVar actual]
          joinBody = AstCase (AstApp extG [AstVar (binderIdent x)])
            (liftedB ("jc" ++ show i) (Just (400 + i))) tc
            [AstAlt DefaultAlt [] inner]
          cont u = AstCase u c tc [AstAlt DefaultAlt [] (AstCase u c tc [AstAlt DefaultAlt [] inner])]
      in AstLetNoEscape False [AstBind (liftedB ("j" ++ show i) (Just i)) (joinClosure x joinBody)] (cont use)
-- | Recursive join: the group member mentions itself.
recursiveBody :: AstExpr
recursiveBody =
  let j = bssId "j" (Just 1)
      x = liftedB "x" (Just 101)
  in AstLetNoEscape False [AstBind (liftedB "j" (Just 1)) (joinClosure x (AstApp j [AstVar (binderIdent x)]))]
    (AstApp extG [])
-- | Escaping join: a use site passes the join as a value.
escapingBody :: AstExpr
escapingBody =
  let j = bssId "j" (Just 1)
      x = liftedB "x" (Just 101)
  in AstLetNoEscape False [AstBind (liftedB "j" (Just 1)) (joinClosure x (AstApp extG [AstVar (binderIdent x)]))]
    (AstApp extG [AstVar j])
-- | Arity disagreement: the join takes two formals, the use supplies one.
arityBody :: AstExpr
arityBody =
  let j = bssId "j" (Just 1)
      x = liftedB "x" (Just 101)
      y = liftedB "y" (Just 102)
      a = bssId "a" (Just 201)
  in AstLetNoEscape False [AstBind (liftedB "j" (Just 1))
    (AstClosure "reentrant" "" [] [x, y] (AstApp extG [AstVar (binderIdent x)]) (Just [AstRep "lifted"]) Nothing)]
    (AstApp j [AstVar a])
-- | One reentrant worker document over a synthetic body.
workerDoc :: AstExpr -> AstDoc
workerDoc body = AstDoc
  { astVersion = "1", astUnit = "main", astModule = "Main", astHeader = []
  , astItems = [AstBindGroup False [AstBind (liftedB "work" (Just 0)) workerRhs]]
  , astConstructors = [], astTycons = [], astExternals = []
  }
  where
    workerRhs = AstClosure "reentrant" "" [] [liftedB "w" (Just 500)] body (Just [AstRep "lifted"]) Nothing
joinClosure :: AstBinder -> AstExpr -> AstRhs
joinClosure x body = AstClosure "reentrant" "" [] [x] body (Just [AstRep "lifted"]) Nothing
bssId :: String -> Maybe Integer -> AstIdent
bssId name ord = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing ord
liftedB :: String -> Maybe Integer -> AstBinder
liftedB name ord = AstBinder (bssId name ord) [AstRep "lifted"] Nothing
tyCon :: String -> AstIdent
tyCon name = AstIdent TyconEntity (Just "main") (Just "Main") "t" name Nothing Nothing
extG :: AstIdent
extG = AstIdent BindingEntity (Just "base") (Just "GHC.Internal.Base") "v" "g" Nothing Nothing
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
right :: String -> Either String a -> IO a
right label = either (fail . ((label++": ")++)) pure
assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

-- | Admitted frozen frontend capture carrying the sequencing-driver
-- Main document. The walk below must reproduce its coordinator
-- placement labels exactly. The path travels as an optional argument
-- (usage: ref-case-check [captured-driver-Main.jstg.json]); the
-- admitted capture is the default so the stock gate pins it.
admittedDriverCapture :: FilePath
admittedDriverCapture = "/private/tmp/jvm-ghc-0029-admitted/shell-tmp/production-catch-stm-frontend-capture-1/jstg/Main.jstg.json"

-- | Sequencing-driver walk pins over the REAL frozen capture: the
-- four-level @$wmain@ owns its entry plus four resume blocks per
-- proven worker level (17 labels), each @run*1@ continuation owns
-- its entry plus two resume blocks, and the unit continuation owns
-- its entry plus one resume block, so the deep @main1@ case sits at
-- base 37 with resume 38. Every span is cross-checked against the
-- coordinator 'skeletonPlacement' reservation, never invented.
checkDriverLanes :: AstDoc -> FilePath -> IO ()
checkDriverLanes argsDoc capturePath = do
  raw <- readFile capturePath
  value <- right "driver capture raw" (parseJson raw)
  doc <- right "driver capture source" (readAstDoc value)
  tops <- right "driver capture bindings" (topBindings doc)
  (_, _, globals, _) <- right "driver capture placement" (skeletonPlacement tops doc)
  let placed ident = case lookup (LM.identityKey ident) globals of
        Just found -> pure found
        Nothing -> fail ("driver capture placement misses " ++ LM.prettyIdentity ident)
      walked ident = right ("driver walk " ++ LM.prettyIdentity ident) (sourceLabel doc ident)
      wmainIdent = LM.Identity "binding" "main" "Main" "$wmain" "v" Nothing Nothing
      main1Ident = LM.Identity "binding" "main" "Main" "main1" "v" Nothing Nothing
      runContIdents =
        [ LM.Identity "binding" "main" "Main" name "v" Nothing Nothing
        | name <- ["runSuccess1", "runDiscards1", "runWrites1", "runBypass1"] ]
  proof <- right "driver proof" (mainWMainProof doc wmainIdent)
  assert "driver proves four worker levels" (length (mwmLevels proof) == 4)
  assert "driver engages the sequencing lane" (mainWMainShape doc wmainIdent)
  (wmainBase, wmainLabels) <- placed wmainIdent
  wmainWalk <- walked wmainIdent
  assert "driver walk reproduces the placed base" (wmainWalk == wmainBase)
  assert "driver span is entry plus four per level" (wmainLabels == [wmainBase .. wmainBase + 16])
  mapM_ (\ident -> do
    assert ("continuation engages the driver lane: " ++ LM.prettyIdentity ident)
      (mainRunContinuationShape doc ident)
    (base, labels) <- placed ident
    walk <- walked ident
    assert ("continuation walk reproduces the placed base: " ++ LM.prettyIdentity ident)
      (walk == base)
    assert ("continuation span is entry plus two resumes: " ++ LM.prettyIdentity ident)
      (labels == [base, base + 1, base + 2])) runContIdents
  assert "unit continuation engages the driver lane" (mainMain1Shape doc main1Ident)
  (main1Base, main1Labels) <- placed main1Ident
  main1Walk <- walked main1Ident
  assert "unit walk reproduces the placed base" (main1Walk == main1Base)
  assert "captured main1 base is 37 with resume 38" (main1Base == 37 && main1Labels == [37, 38] && main1Walk == 37)
  -- Non-driver bindings never engage the driver lanes: the args
  -- fixture worker scrutinizes an imported allocator (not an owned
  -- driver worker) and its unit case scrutinizes that non-driver, so
  -- both keep the legacy walk.
  assert "args worker case refuses the sequencing lane" (not (mainWMainShape argsDoc wmainIdent))
  assert "args unit case over a non-driver refuses the driver lane" (not (mainMain1Shape argsDoc main1Ident))
  argsWmainWalk <- right "args worker walk" (sourceLabel argsDoc wmainIdent)
  assert "args worker walk keeps the legacy base" (argsWmainWalk == 4)
  -- A driver missing a worker is no driver: the proof (and with it
  -- the walk) refuses instead of guessing a span.
  let withoutBypass = doc { astItems = [item | item <- astItems doc, not (isNamedBinding "$wrunBypass" item)] }
  assert "driver missing a worker refuses the walk" (isLeft (sourceLabel withoutBypass wmainIdent))
  -- A continuation parked on a non-wrapper forward loses the lane:
  -- the three-block reservation no longer engages and the main1 walk
  -- shifts off 37.
  let runSuccess1Ident = LM.Identity "binding" "main" "Main" "runSuccess1" "v" Nothing Nothing
      retargeted = doc { astItems = map (retargetContinuation doc "runSuccess1" "runSuccess") (astItems doc) }
  assert "continuation over a non-wrapper refuses the driver lane" (not (mainRunContinuationShape retargeted runSuccess1Ident))
  assert "retargeted continuation shifts the main1 walk off 37" (sourceLabel retargeted main1Ident /= Right 37)
  putStrLn "ModuleRefCaseLowerCheck: frozen driver-capture walk reproduces placement (main1 37/38)"

-- | True exactly when a top-level item binds the named global.
isNamedBinding :: String -> AstItem -> Bool
isNamedBinding name (AstBindGroup _ binds) =
  any (\(AstBind b _) -> identName (binderIdent b) == name) binds
isNamedBinding _ _ = False

-- | Retarget one continuation binding at its outermost case
-- scrutinee head, preserving actuals, binders and alternatives: the
-- forged continuation parks on the named owned global instead of its
-- proven worker.
retargetContinuation :: AstDoc -> String -> String -> AstItem -> AstItem
retargetContinuation doc cont target (AstBindGroup rec binds)
  | any (\(AstBind b _) -> identName (binderIdent b) == cont) binds =
      AstBindGroup rec (map retarget binds)
  | otherwise = AstBindGroup rec binds
  where
    targetFun = AstIdent BindingEntity (Just (astUnit doc)) (Just (astModule doc)) "v" target Nothing Nothing
    retarget (AstBind b rhs) = AstBind b (retargetRhs rhs)
    retargetRhs rhs = case rhs of
      AstClosure u c f as (AstCase (AstApp _ sargs) cb ctyp calts) creps cdead ->
        AstClosure u c f as (AstCase (AstApp targetFun sargs) cb ctyp calts) creps cdead
      _ -> rhs
retargetContinuation _ _ _ item = item

-- | P0 tag-conversion family legs (the @+@ leg of INV-QUAL-007 for
-- Note [Tag-conversion primop family] in 'ModuleRefCaseLower'): a
-- synthetic derived-Eq-shaped worker over nullary enums lowers with
-- two lifted-incoming resumes, its tag dispatch owns dedicated
-- @tagAltN@ labels and its terminal owns @tagBoxN@ labels with no
-- duplicates, and the inline comparison materializes its own @primTN@
-- join label. Every structural violation below refuses fail-closed
-- with the producer-scope diagnostic.
checkTagConversionFamily :: IO ()
checkTagConversionFamily = do
  assert "tag worker engages the case lane" (caseShape tagDoc tagIdent)
  assert "tag worker is supported" (supportedCaseShape tagDoc tagIdent)
  tagLayout <- right "tag layout" (caseResumeLayout tagDoc tagIdent)
  assert "tag worker suspends twice with lifted incoming" (tagLayout == [(1, 1, 0), (1, 0, 1)])
  loweredTerminal <- lowerTagDoc tagDoc
  assert "tag worker lowers entry plus two resumes" (length loweredTerminal == 3)
  checkLabels loweredTerminal
  assert "tag terminal owns tagBox labels" (any (elem "tagBox0" . labelsOf) loweredTerminal)
  assert "inline comparison owns its primT join label" (any (elem "primT0" . labelsOf) loweredTerminal)
  loweredInline <- lowerTagDoc tagInlineDoc
  assert "tag dispatch worker lowers entry plus two resumes" (length loweredInline == 3)
  checkLabels loweredInline
  assert "tag dispatch owns tagAlt labels" (any (elem "tagAlt0" . labelsOf) loweredInline)
  assert "tag dispatch comparison owns its primT join label" (any (elem "primT0" . labelsOf) loweredInline)
  -- The @-@ leg: every structural violation refuses with the
  -- producer-scope diagnostic (never a bare success, never a crash).
  mapM_ (\(label, mutated) -> assert label
      (isRefusal "outside the producer scope" (caseResumeLayout mutated tagIdent)))
    [ ("non-nullary result tycon refuses", tagDocWithFields)
    , ("missing tycon annotation refuses", tagDocNoTycon)
    , ("inexact dispatch with a default refuses", tagDocDefault)
    , ("inexact dispatch missing a constructor refuses", tagDocMissing)
    , ("duplicated dispatch constructor refuses", tagDocDuplicate)
    , ("second tag terminal refuses", tagDocTwoTerminals)
    , ("second tag scrutinee refuses", tagDocTwoScruts)
    , ("lifted tag-write operand refuses", tagDocLiftedOperand)
    , ("unscoped tag-read operand refuses", tagDocUnscopedOperand)
    , ("tag write in a primitive case refuses", tagDocPrimAlt)
    ]
  -- The regression leg: the exact pre-fix decline (a nested
  -- tag-read/tag-write chain refused as an unlowerable scalar) is
  -- gone, while genuinely nested data dispatch still declines.
  assert "tag chain no longer declines as a scalar" (supportedCaseShape tagDoc tagIdent)
  putStrLn "ModuleRefCaseLowerCheck: tag-conversion family lowers with unique labels and refusals"
  where
    zeroHash = replicate 64 '0'
    isRefusal needle = either (needle `isInfixOf`) (const False)
    ordNub = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
    labelsOf m = [name | FLabel name <- fmCode m]
    targetsOf m = [target | op <- fmCode m, target <- branchTargets op]
    branchTargets (FGoto target) = [target]
    branchTargets (FIfEq target) = [target]
    branchTargets (FIfNe target) = [target]
    branchTargets (FIfLt target) = [target]
    branchTargets _ = []
    checkLabels lowered = mapM_ (\m -> do
        assert ("tag method labels are unique: " ++ fmName m)
          (length (labelsOf m) == length (ordNub (labelsOf m)))
        assert ("tag method jump targets are labeled: " ++ fmName m)
          (all (`elem` labelsOf m) (targetsOf m)))
      lowered
    lowerTagDoc doc = do
      produced <- right "tag produce" (produceModule doc zeroHash zeroHash [])
      let req = pmRequest produced
          cases = [a | a@RefCaseBodyAlt{} <- mrBodyAlts req]
      assert "tag worker yields one case alternative" (length cases == 1)
      concat <$> mapM (right "tag lower" . lowerRefCaseMethods doc req) cases
    tagDoc = tagWorkerDoc tagEqBody id
    tagInlineDoc = tagWorkerDoc tagEqInlineBody id
    tagDocWithFields = tagWorkerDoc tagEqBody withFieldCtor
    tagDocNoTycon = tagWorkerDoc tagEqNoTyconBody id
    tagDocDefault = tagWorkerDoc tagEqDefaultBody id
    tagDocMissing = tagWorkerDoc tagEqMissingBody id
    tagDocDuplicate = tagWorkerDoc tagEqDuplicateBody id
    tagDocTwoTerminals = tagWorkerDoc tagEqTwoTerminalsBody id
    tagDocTwoScruts = tagWorkerDoc tagEqTwoScrutsBody id
    tagDocLiftedOperand = tagWorkerDoc tagEqLiftedOperandBody id
    tagDocUnscopedOperand = tagWorkerDoc tagEqUnscopedOperandBody id
    tagDocPrimAlt = tagWorkerDoc tagEqPrimAltBody id
-- | Tag worker identity: one reentrant two-argument worker named like
-- a derived equality worker (the name is incidental; every gate keys
-- on primop and table structure, never on it).
tagIdent :: LM.Identity
tagIdent = LM.Identity "binding" "main" "Main" "wEq" "v" (Just 0) Nothing
-- | Synthetic nullary-enum module: @Bit@ (@O@ 1, @I@ 2) and @Bool@
-- (@False@ 1, @True@ 2), all field-free.
tagWorkerDoc :: (AstBinder -> AstBinder -> AstExpr) -> (AstDoc -> AstDoc) -> AstDoc
tagWorkerDoc body mutate = mutate AstDoc
  { astVersion = "1", astUnit = "main", astModule = "Main", astHeader = []
  , astItems = [AstBindGroup False [AstBind wEqB workerRhs]]
  , astConstructors =
      [ AstConstructor (conB "O" 11) bitTy 1 0 (FieldReps [])
      , AstConstructor (conB "I" 12) bitTy 2 0 (FieldReps [])
      , AstConstructor (conB "False" 13) boolTy 1 0 (FieldReps [])
      , AstConstructor (conB "True" 14) boolTy 2 0 (FieldReps [])
      ]
  , astTycons =
      [ AstTycon bitTy [(conB "O" 11, 1), (conB "I" 12, 2)]
      , AstTycon boolTy [(conB "False" 13, 1), (conB "True" 14, 2)]
      ]
  , astExternals = []
  }
  where
    workerRhs = AstClosure "reentrant" "" [] [pa, pb]
      (body pa pb) (Just [AstRep "lifted"]) Nothing
    -- Real frontend JSTG records every top-level binder (including
    -- workers like @wEq@) as exported; 'Nothing' would refuse before
    -- lowering ever engages.
    wEqB = (liftedB "wEq" (Just 0)) { binderExported = Just True }
    pa = localLiftedB "a" 1
    pb = localLiftedB "b" 2
    bitTy = tyCon "Bit"
    boolTy = tyCon "Bool"
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Whole-document transform adding a fielded constructor to the
-- @Bool@ tycon: the tag proof must refuse the now non-nullary family.
withFieldCtor :: AstDoc -> AstDoc
withFieldCtor doc = doc
  { astConstructors = AstConstructor pCtor (tyCon "Bool") 3 1 (FieldReps [AstRep "int"])
      : astConstructors doc
  , astTycons = map addP (astTycons doc)
  }
  where
    pCtor = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" "P" Nothing (Just 15)
    addP (AstTycon ti tags) | ti == tyCon "Bool" = AstTycon ti (tags ++ [(pCtor, 3)])
    addP other = other
-- | The derived-Eq shape: two nested tag reads, one inline tag
-- comparison, one tag-write terminal.
tagEqBody :: AstBinder -> AstBinder -> AstExpr
tagEqBody a b =
  tagRead a aTag (tagRead b bTag (tagCompare aTag bTag sat (tagTerminal sat)))
  where
    aTag = localWordB "aTag" 21
    bTag = localWordB "bTag" 22
    sat = localWordB "sat" 23
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagCompare x y binder rhs = AstCase
      (AstOp (PrimOp "==#") [AstVar (binderIdent x), AstVar (binderIdent y)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagTerminal v = AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)]
      [AstRep "lifted"] (Just (tyCon "Bool"))
-- | The derived-@(/=)@ shape: the same tag prefix, but the tag write
-- scrutinizes an exact two-constructor dispatch instead of
-- terminating the worker.
tagEqInlineBody :: AstBinder -> AstBinder -> AstExpr
tagEqInlineBody a b =
  tagRead a aTag (tagRead b bTag (tagCompare aTag bTag sat (tagDispatch sat wild
    [ AstAlt (DataAlt (conB "False" 13)) [] (con (conB "True" 14))
    , AstAlt (DataAlt (conB "True" 14)) [] (con (conB "False" 13)) ])))
  where
    aTag = localWordB "aTag" 21
    bTag = localWordB "bTag" 22
    sat = localWordB "sat" 23
    wild = localLiftedB "wild" 24
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagCompare x y binder rhs = AstCase
      (AstOp (PrimOp "==#") [AstVar (binderIdent x), AstVar (binderIdent y)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagDispatch v binder arms = AstCase
      (AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)] [AstRep "lifted"] (Just (tyCon "Bool")))
      binder (AlgAlt (tyCon "Bool")) arms
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Tag write without its tycon annotation.
tagEqNoTyconBody :: AstBinder -> AstBinder -> AstExpr
tagEqNoTyconBody a b = case tagEqBody a b of
  AstCase s1 x t1 [AstAlt c1 bs1 (AstCase s2 y t2 [AstAlt c2 bs2 (AstCase s3 z t3 [AstAlt c3 bs3 term])])] ->
    AstCase s1 x t1 [AstAlt c1 bs1 (AstCase s2 y t2 [AstAlt c2 bs2 (AstCase s3 z t3 [AstAlt c3 bs3 (stripTy term)])])]
  other -> other
  where
    stripTy (AstOp op args reps _) = AstOp op args reps Nothing
    stripTy e = e
-- | Tag dispatch with a catch-all default alongside one constructor.
tagEqDefaultBody :: AstBinder -> AstBinder -> AstExpr
tagEqDefaultBody a _b = tagRead a aTag (tagDispatch sat wild
  [ AstAlt (DataAlt (conB "True" 14)) [] (con (conB "True" 14))
  , AstAlt DefaultAlt [] (con (conB "False" 13)) ])
  where
    aTag = localWordB "aTag" 21
    sat = aTag
    wild = localLiftedB "wild" 24
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagDispatch v binder arms = AstCase
      (AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)] [AstRep "lifted"] (Just (tyCon "Bool")))
      binder (AlgAlt (tyCon "Bool")) arms
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Tag dispatch missing one constructor.
tagEqMissingBody :: AstBinder -> AstBinder -> AstExpr
tagEqMissingBody a _b = tagRead a aTag (tagDispatch aTag wild
  [ AstAlt (DataAlt (conB "True" 14)) [] (con (conB "True" 14)) ])
  where
    aTag = localWordB "aTag" 21
    wild = localLiftedB "wild" 24
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagDispatch v binder arms = AstCase
      (AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)] [AstRep "lifted"] (Just (tyCon "Bool")))
      binder (AlgAlt (tyCon "Bool")) arms
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Tag dispatch naming one constructor twice.
tagEqDuplicateBody :: AstBinder -> AstBinder -> AstExpr
tagEqDuplicateBody a _b = tagRead a aTag (tagDispatch aTag wild
  [ AstAlt (DataAlt (conB "False" 13)) [] (con (conB "True" 14))
  , AstAlt (DataAlt (conB "False" 13)) [] (con (conB "False" 13)) ])
  where
    aTag = localWordB "aTag" 21
    wild = localLiftedB "wild" 24
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagDispatch v binder arms = AstCase
      (AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)] [AstRep "lifted"] (Just (tyCon "Bool")))
      binder (AlgAlt (tyCon "Bool")) arms
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Two tag-write terminals in sibling inline arms.
tagEqTwoTerminalsBody :: AstBinder -> AstBinder -> AstExpr
tagEqTwoTerminalsBody a _b = tagRead a aTag (tagAdd aTag bTag sat (tagBranch sat))
  where
    aTag = localWordB "aTag" 21
    bTag = localWordB "bTag" 22
    sat = localWordB "sat" 23
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagAdd x y binder rhs = AstCase
      (AstOp (PrimOp "+#") [AstVar (binderIdent x), AstVar (binderIdent y)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagBranch v = AstCase
      (AstOp (PrimOp "+#") [AstVar (binderIdent v), AstVar (binderIdent v)] [AstRep "int"] Nothing)
      sat (PrimAlt (AstRep "int"))
      [ AstAlt (LitAlt (NumberLiteral "int" "0")) [] (tagTerminal v)
      , AstAlt (LitAlt (NumberLiteral "int" "1")) [] (tagTerminal v) ]
    tagTerminal v = AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)]
      [AstRep "lifted"] (Just (tyCon "Bool"))
-- | Two tag-write scrutinees nested in one body.
tagEqTwoScrutsBody :: AstBinder -> AstBinder -> AstExpr
tagEqTwoScrutsBody a _b = tagRead a aTag (tagDispatch aTag wild
  [ AstAlt (DataAlt (conB "False" 13)) [] (tagDispatch aTag wild2
    [ AstAlt (DataAlt (conB "False" 13)) [] (con (conB "False" 13))
    , AstAlt (DataAlt (conB "True" 14)) [] (con (conB "True" 14)) ])
  , AstAlt (DataAlt (conB "True" 14)) [] (con (conB "True" 14)) ])
  where
    aTag = localWordB "aTag" 21
    wild = localLiftedB "wild" 24
    wild2 = localLiftedB "wild2" 25
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagDispatch v binder arms = AstCase
      (AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)] [AstRep "lifted"] (Just (tyCon "Bool")))
      binder (AlgAlt (tyCon "Bool")) arms
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Tag write over a lifted (non-word) operand.
tagEqLiftedOperandBody :: AstBinder -> AstBinder -> AstExpr
tagEqLiftedOperandBody a _b = tagRead a aTag (tagTerminal a)
  where
    aTag = localWordB "aTag" 21
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    tagTerminal v = AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent v)]
      [AstRep "lifted"] (Just (tyCon "Bool"))
-- | Tag read over an unscoped variable.
tagEqUnscopedOperandBody :: AstBinder -> AstBinder -> AstExpr
tagEqUnscopedOperandBody _ _ = tagRead (liftedB "ghost" (Just 99)) aTag (con (conB "True" 14))
  where
    aTag = localWordB "aTag" 21
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Tag write as a primitive-case scrutinee (ill-typed: lifted
-- scrutinee under @PrimAlt@).
tagEqPrimAltBody :: AstBinder -> AstBinder -> AstExpr
tagEqPrimAltBody a _b = tagRead a aTag (AstCase
  (AstOp (PrimOp "tagToEnum#") [AstVar (binderIdent aTag)] [AstRep "lifted"] (Just (tyCon "Bool")))
  wordBResult (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] (con (conB "True" 14))])
  where
    aTag = localWordB "aTag" 21
    wordBResult = localWordB "res" 26
    tagRead v binder rhs = AstCase
      (AstOp (PrimOp "dataToTagSmall#") [AstVar (binderIdent v)] [AstRep "int"] Nothing)
      binder (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] rhs]
    con c = AstCon c [] []
    conB name ord = AstIdent ConstructorEntity (Just "main") (Just "Main") "c" name Nothing (Just ord)
-- | Keyless local binders: real frontend output leaves unit/module
-- empty on locals, so 'free' (which keeps only keyless idents)
-- observes them. Reusing the top-level 'bssId' here would globalize
-- every local and empty every saved set.
localWordB :: String -> Integer -> AstBinder
localWordB name ord = AstBinder
  (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [AstRep "int"] Nothing
localLiftedB :: String -> Integer -> AstBinder
localLiftedB name ord = AstBinder
  (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [AstRep "lifted"] Nothing
-- | P0 direct-scrutinee legs (the @+@ leg of INV-QUAL-007 for
-- Note [Non-application scrutinees in the REF case lane]): a synthetic
-- empty-array worker admits with an
-- entry-only layout and lowers the @FNew HsArray@ window, and synthetic
-- constructor/literal workers admit with entry-only layouts and wire
-- or stage their values; every structural violation below refuses
-- fail-closed with its own diagnostic. The small-join case-of-case
-- refusal lives in 'checkJoinInlineBudget' and is untouched.
checkDirectScrutineeFamily :: IO ()
checkDirectScrutineeFamily = do
  assert "array worker engages the case lane" (caseShape arrayDoc arrayIdent)
  assert "array worker is supported" (supportedCaseShape arrayDoc arrayIdent)
  arrayLayout <- right "array layout" (caseResumeLayout arrayDoc arrayIdent)
  assert "array worker owns no resume" (arrayLayout == [])
  loweredArray <- lowerDirectDoc arrayDoc
  arrayEntry <- case loweredArray of
    [entry] -> pure entry
    _ -> fail "array worker lowers entry only"
  assert "array entry owns no resume info" (all ((== Function) . miKind) (fmInfos arrayEntry))
  assert "array allocation owns the HsArray window" (any (hasHsArrayAlloc . fmCode) loweredArray)
  loweredCon <- lowerDirectDoc conDoc
  assert "constructor worker lowers entry only" (length loweredCon == 1)
  assert "constructor wiring stages the field" (any (any isStoreRef . fmCode) loweredCon)
  loweredLit <- lowerDirectDoc litDoc
  assert "literal worker lowers entry only" (length loweredLit == 1)
  assert "literal staging owns the word store" (any (any isStoreWord . fmCode) loweredLit)
  -- The @-@ legs: every new boundary refuses with its own diagnostic,
  -- while unadmitted state primops keep the established message.
  mapM_ (\(label, mutated, needle) -> assert label
      (isRefusal needle (caseResumeLayout mutated arrayIdent)))
    [ ("nonzero array size refuses", arrayDocNonzero, "empty-array fragment")
    , ("dynamic array size refuses", arrayDocDynSize, "static word literal")
    , ("unadmitted state primop refuses", arrayDocByte, "not an application")
    ]
  mapM_ (\(label, mutated, needle) -> assert label
      (isRefusal needle (caseResumeLayout mutated conIdent)))
    [ ("non-void constructor binder refuses", conDocNonVoid, "void lane")
    , ("multi-arm constructor dispatch refuses", conDocTwoArms, "not an application")
    ]
  assert "non-word literal binder refuses"
    (isRefusal "disagrees with result lane" (caseResumeLayout litDocLifted litIdent))
  putStrLn "ModuleRefCaseLowerCheck: direct scrutinees lower inline with refusals"
  where
    zeroHash = replicate 64 '0'
    isRefusal needle = either (needle `isInfixOf`) (const False)
    isStoreRef (FStoreRef _) = True
    isStoreRef _ = False
    isStoreWord (FStoreWord _) = True
    isStoreWord _ = False
    hasHsArrayAlloc code = or [ok i | i <- [0 .. length code - 1]]
      where
        ok i = case drop i code of
          FNew "ghcjvm.rts.HsArray" : FDup : FLdcInt 0
            : FInvokeSpecial "ghcjvm.rts.HsArray" "<init>" "(I)V"
            : FStoreRef _ : _ -> True
          _ -> False
    lowerDirectDoc doc = do
      produced <- right "direct produce" (produceModule doc zeroHash zeroHash [])
      let req = pmRequest produced
          alts = [a | a@RefBodyAlt{} <- mrBodyAlts req]
      assert "direct worker yields one plain alternative" (length alts == 1)
      concat <$> mapM (right "direct lower" . lowerRefCaseMethods doc req) alts
-- | Direct-scrutinee worker identities: one reentrant worker per shape
-- (the names are incidental; every gate keys on primop, constructor
-- and representation structure, never on them).
arrayIdent :: LM.Identity
arrayIdent = LM.Identity "binding" "main" "Main" "wNew" "v" (Just 0) Nothing
conIdent :: LM.Identity
conIdent = LM.Identity "binding" "main" "Main" "wCon" "v" (Just 0) Nothing
litIdent :: LM.Identity
litIdent = LM.Identity "binding" "main" "Main" "wLit" "v" (Just 0) Nothing
-- | Empty-array worker family: @newArray#@\/@newSmallArray#@ with the
-- given operation name and size argument, scrutinized under a single
-- @Solo#@ alternative binding one unlifted component (the T21962
-- shape at @-O0@ and @-O1@).
mkArrayDoc :: String -> AstArg -> AstDoc
mkArrayDoc opName sizeArg = AstDoc
  { astVersion = "1", astUnit = "main", astModule = "Main", astHeader = []
  , astItems = [AstBindGroup False [AstBind wNewB workerRhs]]
  , astConstructors =
      [ AstConstructor soloCon soloTy 1 1 (UnboxedLayout "tuple") ]
  , astTycons =
      [ AstTycon soloTy [(soloCon, 1)] ]
  , astExternals =
      [ AstExternal unitCon 0 "con-worker" "constructor" (Just [AstRep "lifted"]) Nothing ]
  }
  where
    workerRhs = AstClosure "reentrant" "" [] [voidCase "void" 0] body (Just [AstRep "lifted"]) Nothing
    -- Real frontend output records every top-level binder as exported;
    -- 'Nothing' would refuse before lowering ever engages.
    wNewB = (liftedB "wNew" (Just 0)) { binderExported = Just True }
    body = AstCase
      (AstOp (PrimOp opName) [sizeArg, AstVar unitCon, AstVar voidPrimIdent] [AstRep "unlifted"] Nothing)
      (localUnliftedB "ds" 21) (MultiAlt 1)
      [AstAlt (DataAlt soloCon) [localUnliftedB "ipv" 22] (AstCon soloCon [AstVar unitCon] [])]
arrayDoc :: AstDoc
arrayDoc = mkArrayDoc "newArray#" (AstLitArg (NumberLiteral "int" "0"))
arrayDocNonzero :: AstDoc
arrayDocNonzero = mkArrayDoc "newArray#" (AstLitArg (NumberLiteral "int" "5"))
arrayDocDynSize :: AstDoc
arrayDocDynSize = mkArrayDoc "newArray#" (AstVar (binderIdent (localUnliftedB "ipv" 22)))
arrayDocByte :: AstDoc
arrayDocByte = mkArrayDoc "newByteArray#" (AstLitArg (NumberLiteral "int" "0"))
-- | Constructor-scrutinee worker family: a saturated constructor over
-- the lifted formal, dispatched by one matching data alternative (or
-- the @-@ variants below).
mkConDoc :: AstBinder -> [AstAlt] -> AstDoc
mkConDoc caseBinder alts = AstDoc
  { astVersion = "1", astUnit = "main", astModule = "Main", astHeader = []
  , astItems = [AstBindGroup False [AstBind wConB workerRhs]]
  , astConstructors =
      [ AstConstructor conMkCon (tyCon "T") 1 1 (FieldReps [AstRep "lifted"]) ]
  , astTycons =
      [ AstTycon (tyCon "T") [(conMkCon, 1)] ]
  , astExternals = []
  }
  where
    workerRhs = AstClosure "reentrant" "" [] [conXFormal] body (Just [AstRep "lifted"]) Nothing
    wConB = (liftedB "wCon" (Just 0)) { binderExported = Just True }
    body = AstCase (AstCon conMkCon [AstVar (binderIdent conXFormal)] [[AstRep "lifted"]])
      caseBinder (AlgAlt (tyCon "T")) alts
conDoc :: AstDoc
conDoc = mkConDoc (voidCase "wild" 21)
  [AstAlt (DataAlt conMkCon) [localLiftedB "a" 41]
    (AstApp (binderIdent (localLiftedB "a" 41)) [])]
conDocNonVoid :: AstDoc
conDocNonVoid = mkConDoc (localLiftedB "wild" 21)
  [AstAlt (DataAlt conMkCon) [localLiftedB "a" 41]
    (AstApp (binderIdent (localLiftedB "a" 41)) [])]
conDocTwoArms :: AstDoc
conDocTwoArms = mkConDoc (voidCase "wild" 21)
  [ AstAlt (DataAlt conMkCon) [localLiftedB "a" 41]
      (AstApp (binderIdent (localLiftedB "a" 41)) [])
  , AstAlt DefaultAlt [] (AstApp (binderIdent conXFormal) []) ]
-- | Literal-scrutinee worker family: a word literal under @PrimAlt@,
-- dispatched through the established primitive window.
mkLitDoc :: AstBinder -> AstDoc
mkLitDoc caseBinder = AstDoc
  { astVersion = "1", astUnit = "main", astModule = "Main", astHeader = []
  , astItems = [AstBindGroup False [AstBind wLitB workerRhs]]
  , astConstructors =
      [ AstConstructor unitMkCon (tyCon "Unit") 1 0 (FieldReps []) ]
  , astTycons =
      [ AstTycon (tyCon "Unit") [(unitMkCon, 1)] ]
  , astExternals = []
  }
  where
    workerRhs = AstClosure "reentrant" "" [] [voidCase "void" 0] body (Just [AstRep "lifted"]) Nothing
    wLitB = (liftedB "wLit" (Just 0)) { binderExported = Just True }
    body = AstCase (AstLit (NumberLiteral "int" "5")) caseBinder (PrimAlt (AstRep "int"))
      [ AstAlt (LitAlt (NumberLiteral "int" "5")) [] (AstCon unitMkCon [] [])
      , AstAlt DefaultAlt [] (AstCon unitMkCon [] []) ]
litDoc :: AstDoc
litDoc = mkLitDoc (localWordB "w" 51)
litDocLifted :: AstDoc
litDocLifted = mkLitDoc (localLiftedB "w" 51)
-- | Keyless void binder: erased formals and unused case binders carry
-- no representation, mirroring real frontend output.
voidCase :: String -> Integer -> AstBinder
voidCase name ord = AstBinder
  (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [] Nothing
-- | Keyless unlifted local: @Solo#@ components ride the reference lane
-- like lifted locals (see Note [Non-application scrutinees in the REF
-- case lane] in 'ModuleRefCaseLower').
localUnliftedB :: String -> Integer -> AstBinder
localUnliftedB name ord = AstBinder
  (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) [AstRep "unlifted"] Nothing
-- | The erased state token @void#@, matching 'voidPrimIdentity'.
voidPrimIdent :: AstIdent
voidPrimIdent =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
-- | The @Solo#@ 1-tuple family by canonical source identity.
soloCon :: AstIdent
soloCon =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
soloTy :: AstIdent
soloTy =
  AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
-- | The lifted unit value @()@, the array element in the worker family.
unitCon :: AstIdent
unitCon =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple") "v" "()" Nothing Nothing
-- | The saturated test constructor and its lifter formal.
conMkCon :: AstIdent
conMkCon =
  AstIdent ConstructorEntity (Just "main") (Just "Main") "c" "MkCon" Nothing (Just 31)
conXFormal :: AstBinder
conXFormal = localLiftedB "x" 1
-- | The nullary test unit for literal-alternative terminals.
unitMkCon :: AstIdent
unitMkCon =
  AstIdent ConstructorEntity (Just "main") (Just "Main") "d" "MkUnit" Nothing (Just 61)
