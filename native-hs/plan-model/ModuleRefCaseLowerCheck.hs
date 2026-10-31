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
import Control.Monad (mapM_, unless)
import Data.List (isInfixOf)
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

main :: IO ()
main = do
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
