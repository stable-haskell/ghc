-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-shape and emitted-method checks for terminal raise# lowering.
module Main (main) where

import Control.Monad (unless)
import System.Environment (getArgs)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (fmBinding, fmCode, fmInfos, fmOwner)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  , validateFinishedMethod
  )
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleRaiseTail
import ModuleRequest

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      checkRaise
      checkActualCaptureShape
      refusalChecks
      putStrLn "ModuleRaiseTailCheck: focused checks passed"
    ["--actual-capture", docPath] ->
      checkActualCaptureFile docPath
    _ -> ioError (userError "usage: ModuleRaiseTailCheck [--actual-capture JSTG]")

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- Total code ends (INV-QUAL-004): @init@ and @last@ stay banned, so
-- the forged-suffix probes drop the final operation through the
-- complete-pattern recursion @dropLastOp@, and the bridge-shape
-- gate reads the final operation through @expectLastOp@, which fails
-- closed on an empty code sequence.
dropLastOp :: [a] -> [a]
dropLastOp [] = []
dropLastOp [_] = []
dropLastOp (x : xs) = x : dropLastOp xs

expectLastOp :: [FinishedOp] -> Either String FinishedOp
expectLastOp code = case reverse code of
  (final : _) -> Right final
  [] -> Left "raise method has no operations"

data Fixture = Fixture AstDoc ModuleRequest RefBodyAlt

-- | Synthetic worker with a deliberately non-production name and ordinals:
-- selection must follow the validated shape, never a generated name.
fixture :: String -> Fixture
fixture modul = Fixture doc request alt
  where
    entry = LM.Identity "binding" "test-unit" modul "raiseWorker" "v" (Just 3) Nothing
    full ident = AstIdent BindingEntity (Just "test-unit") (Just modul) "v" ident Nothing (Just 3)
    local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
    formals = [AstBinder (local "x" 5) [AstRep "lifted"] Nothing]
    args = map (AstVar . binderIdent) formals
    rhs = AstClosure "reentrant" "dont-care" [] formals
      (AstOp (PrimOp "raise#") args [AstRep "lifted"] Nothing)
      (Just [AstRep "lifted"]) (Just True)
    doc = AstDoc "2.2-draft" "test-unit" modul []
      [AstBindGroup False [AstBind (AstBinder (full "raiseWorker") [AstRep "lifted"] (Just True)) rhs]]
      [] [] []
    alt = RefBodyAlt entry 7 Function 1 7 [] [] ["lifted"] ["lifted"]
    binding = ModuleBinding entry LM.KindFunction (Just 7) (Just 1)
      (Just ["lifted"]) (Just ["lifted"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b7.info" ["lifted"] [] Nothing))
    request = ModuleRequest "test-unit" modul (replicate 64 'a') (replicate 64 'b')
      [entry] Nothing [] [] [] [] [] [binding] [entry] [] [] [alt]

raiseTriple :: FinishedOp
raiseTriple = FInvokeStatic "ghcjvm.rts.RaiseOps" "raise"
  "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"

expectedCode :: [FinishedOp]
expectedCode =
  [ FLabel "b7"
  , FLoadRef 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , raiseTriple
  , FIReturn
  ]

checkRaise :: IO ()
checkRaise = case fixture "Worker" of
  Fixture doc req alt -> do
    assert "raise source shape accepts a non-production worker name"
      (raiseTailShape doc (rbaIdent alt))
    case lowerRaiseTailMethod doc req alt of
      Left err -> ioError (userError ("raise lowering refused: " ++ err))
      Right method -> do
        assert "raise emitted stack and local types are valid" (verifyRaiseMethod method == Right ())
        assert "raise emitted method passes the admitted finished-method validator"
          (validateMethod method == Right ())
        assert "raise emits the exact terminal bridge sequence" (fmCode method == expectedCode)
        assert "raise status must not be discarded"
          (isLeft (validateMethod method {fmCode = dropLastOp (fmCode method) ++ [FPop, FLdcInt 2, FIReturn]}))
        assert "raise status must not be delayed"
          (isLeft (validateMethod method {fmCode = dropLastOp (fmCode method) ++ [FLdcInt 0, FPop, FIReturn]}))
        assert "raise entry info is 1-formal 0W1R" (fmInfos method == [MethodInfo 7 Function "b7" 1 0 1 0 0 False])
        assert "raise owner follows source module" (fmOwner method == "hs/test-unit/Worker")
        assert "raise returns its caller continuation, not CONTINUE"
          (verifyRaiseMethod (method { fmCode = replaceReturn 0 (fmCode method) }) /= Right ())
        assert "raise wrong bridge descriptor is refused"
          (validateMethod (replaceOp raiseTriple
            (FInvokeStatic "ghcjvm.rts.RaiseOps" "raise" "()V") method) /= Right ())
        assert "raise wrong bridge owner is refused"
          (validateMethod (replaceOp raiseTriple
            (FInvokeStatic "ghcjvm.rts.OtherOps" "raise" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I") method) /= Right ())
        assert "raise uses the exact bridge triple exactly once"
          (count raiseTriple (fmCode method) == 1)

-- | The production capture shape, re-derived field by field from the
-- admitted frontend capture (CatchStmEntry.jstg.json): module
-- CatchStmEntry, unit main, @$wbomb@ ord 0, one lifted formal @e@ ord 0,
-- direct @raise#@ of that formal, lifted result and type reps, proven
-- dead end. No fixture name is special: the synthetic worker above
-- proves the same lane under a different name.
checkActualCaptureShape :: IO ()
checkActualCaptureShape = case captureFixture of
  Fixture doc req alt -> do
    assert "actual capture $wbomb shape is selected" (raiseTailShape doc (rbaIdent alt))
    case lowerRaiseTailMethod doc req alt of
      Left err -> ioError (userError ("actual capture lowering refused: " ++ err))
      Right method -> do
        assert "actual capture emits the exact bridge sequence" (fmCode method == expectedCode7 "b3")
        assert "actual capture passes the admitted finished-method validator"
          (validateCapture method == Right ())
  where
    expectedCode7 label =
      [ FLabel label
      , FLoadRef 1
      , FLoadRef 1
      , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      , FLdcInt 0
      , FArrayLoad
      , raiseTriple
      , FIReturn
      ]

captureFixture :: Fixture
captureFixture = Fixture doc request alt
  where
    entry = LM.Identity "binding" "main" "CatchStmEntry" "$wbomb" "v" (Just 0) Nothing
    full ident = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" ident Nothing (Just 0)
    formal = AstBinder
      (AstIdent BindingEntity Nothing Nothing "v" "e" Nothing (Just 0)) [AstRep "lifted"] Nothing
    rhs = AstClosure "reentrant" "dont-care" [] [formal]
      (AstOp (PrimOp "raise#") [AstVar (binderIdent formal)] [AstRep "lifted"] Nothing)
      (Just [AstRep "lifted"]) (Just True)
    doc = AstDoc "2.2-draft" "main" "CatchStmEntry" []
      [AstBindGroup False [AstBind (AstBinder (full "$wbomb") [AstRep "lifted"] (Just True)) rhs]]
      [] [] []
    alt = RefBodyAlt entry 3 Function 1 3 [] [] ["lifted"] ["lifted"]
    binding = ModuleBinding entry LM.KindFunction (Just 3) (Just 1)
      (Just ["lifted"]) (Just ["lifted"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b3.info" ["lifted"] [] Nothing))
    request = ModuleRequest "main" "CatchStmEntry" (replicate 64 'a') (replicate 64 'b')
      [entry] Nothing [] [] [] [] [] [binding] [entry] [] [] [alt]

-- | Actual capture selector: read a real frontend JSTG document, locate
-- the terminal raise worker by its validated shape (never by name
-- alone), and demand the exact captured inventory: reentrant, no frees,
-- one lifted formal applied as the sole operand, lifted result and
-- type reps, proven dead end.
checkActualCaptureFile :: FilePath -> IO ()
checkActualCaptureFile docPath = do
  docText <- readFile docPath
  docValue <- either (ioError . userError) pure (parseJson docText)
  doc <- either (ioError . userError) pure (readAstDoc docValue)
  assert "actual capture is the CatchStmEntry document"
    (astUnit doc == "main" && astModule doc == "CatchStmEntry")
  selected <- case
      [rhs | AstBindGroup False [AstBind binder rhs] <- astItems doc
        , raiseTailShape doc (mustIdentity (binderIdent binder))] of
    [rhs] -> pure rhs
    [] -> ioError (userError "actual capture holds no terminal raise# worker")
    _ -> ioError (userError "actual capture holds more than one terminal raise# worker")
  case selected of
    AstClosure "reentrant" _ [] [formal] (AstOp (PrimOp "raise#") [AstVar var] [AstRep "lifted"] Nothing)
      (Just [AstRep "lifted"]) (Just True) -> do
      assert "actual capture formal is one lifted local" (validCaptureFormal formal)
      assert "actual capture raises its own formal" (var == binderIdent formal)
    _ -> ioError (userError "actual capture worker is not the exact terminal shape")
  putStrLn "ModuleRaiseTailCheck: actual capture worker selected"
  where
    mustIdentity ident = case ident of
      AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal
        | not (null unit) && not (null modul) && not (null name)
        , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal ->
            LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent
      _ -> LM.Identity "binding" "" "" "" "v" Nothing Nothing

validCaptureFormal :: AstBinder -> Bool
validCaptureFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"]
      && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
  _ -> False

refusalChecks :: IO ()
refusalChecks = case fixture "Worker" of
  Fixture doc req alt -> do
    assert "wrong full entry identity refuses"
      (not (raiseTailShape doc (LM.Identity "binding" "test-unit" "Worker" "other" "v" (Just 3) Nothing)))
    assert "wrong entry ordinal refuses"
      (not (raiseTailShape doc (LM.Identity "binding" "test-unit" "Worker" "raiseWorker" "v" (Just 4) Nothing)))
    assert "wrong operand variable refuses"
      (not (raiseTailShape (replaceBody doc (raiseBody [localVar "y" 5])) (rbaIdent alt)))
    assert "wrong operand ordinal refuses"
      (not (raiseTailShape (replaceBody doc (raiseBody [localVar "x" 6])) (rbaIdent alt)))
    assert "literal operand refuses"
      (not (raiseTailShape (replaceBody doc (AstOp (PrimOp "raise#")
        [AstLitArg (NumberLiteral "int" "1")] [AstRep "lifted"] Nothing)) (rbaIdent alt)))
    assert "free variables refuse"
      (not (raiseTailShape (replaceFrees doc [localIdent "captured" 9]) (rbaIdent alt)))
    assert "two formals refuse"
      (not (raiseTailShape (replaceFormals doc 2) (rbaIdent alt)))
    assert "unlifted formal representation refuses"
      (not (raiseTailShape (replaceFormalReps doc [AstRep "int"]) (rbaIdent alt)))
    assert "unknown primop refuses"
      (not (raiseTailShape (replaceBody doc (AstOp (PrimOp "plusWord#")
        [AstVar (localIdent "x" 5)] [AstRep "lifted"] Nothing)) (rbaIdent alt)))
    assert "raiseIO# defers without admitting"
      (lowerRaiseTailMethod (replaceBody doc (AstOp (PrimOp "raiseIO#")
        [AstVar (localIdent "x" 5)] [AstRep "lifted"] Nothing)) req alt
        == Left "raise tail defers raiseIO# to its own equally-clear slice")
    assert "missing dead-end marker refuses"
      (not (raiseTailShape (replaceDeadEnd doc Nothing) (rbaIdent alt)))
    assert "contradictory arity metadata refuses"
      (isLeft (lowerRaiseTailMethod doc req (alt { rbaArity = 2 })))
    assert "contradictory label/index metadata refuses"
      (isLeft (lowerRaiseTailMethod doc req (alt { rbaLabel = 8 })))
    assert "contradictory refs metadata refuses"
      (isLeft (lowerRaiseTailMethod doc req
        (alt { rbaRefs = [LM.Identity "binding" "test-unit" "Worker" "dep" "v" Nothing Nothing] })))
    assert "contradictory result metadata refuses"
      (isLeft (lowerRaiseTailMethod doc req (alt { rbaResultReps = ["void"] })))
  where
    localVar name ordinal = AstVar (localIdent name ordinal)
    localIdent name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
    raiseBody args = AstOp (PrimOp "raise#") args [AstRep "lifted"] Nothing

replaceBody :: AstDoc -> AstExpr -> AstDoc
replaceBody doc body = doc
  { astItems = map replaceItem (astItems doc) }
  where
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder (rhs { closureBody = body })]
    replaceItem item = item

replaceFrees :: AstDoc -> [AstIdent] -> AstDoc
replaceFrees doc frees = doc
  { astItems = map replaceItem (astItems doc) }
  where
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder (rhs { closureFree = frees })]
    replaceItem item = item

replaceFormals :: AstDoc -> Int -> AstDoc
replaceFormals doc additional = doc
  { astItems = map replaceItem (astItems doc) }
  where
    extra ordinal = AstBinder
      (AstIdent BindingEntity Nothing Nothing "v" ("extra" ++ show ordinal) Nothing (Just ordinal))
      [AstRep "lifted"] Nothing
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder
        (rhs { closureArgs = closureArgs rhs ++ map extra [10 .. 9 + toInteger additional] })]
    replaceItem item = item

replaceFormalReps :: AstDoc -> [AstRep] -> AstDoc
replaceFormalReps doc reps = doc
  { astItems = map replaceItem (astItems doc) }
  where
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder
        (rhs { closureArgs = map (\formal -> formal { binderReps = reps }) (closureArgs rhs) })]
    replaceItem item = item

replaceDeadEnd :: AstDoc -> Maybe Bool -> AstDoc
replaceDeadEnd doc deadEnd = doc
  { astItems = map replaceItem (astItems doc) }
  where
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder (rhs { closureDeadEnd = deadEnd })]
    replaceItem item = item

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

replaceReturn :: Int -> [FinishedOp] -> [FinishedOp]
replaceReturn status code = case reverse code of
  FIReturn : rest -> reverse rest ++ [FLdcInt status, FIReturn]
  _ -> code

replaceOp :: FinishedOp -> FinishedOp -> FinishedMethod -> FinishedMethod
replaceOp old new method = method { fmCode = replaceOne old new (fmCode method) }

replaceOne :: Eq a => a -> a -> [a] -> [a]
replaceOne _ _ [] = []
replaceOne old new (value : rest)
  | value == old = new : rest
  | otherwise = value : replaceOne old new rest

validateMethod :: FinishedMethod -> Either String ()
validateMethod method = validateFinishedMethod
  [fmBinding method]
  [(fmBinding method, 7)]
  [method]
  method

validateCapture :: FinishedMethod -> Either String ()
validateCapture method = validateFinishedMethod
  [fmBinding method]
  [(fmBinding method, 3)]
  [method]
  method

data StackType = IntValue | RefValue | RefArrayValue
  deriving (Eq, Show)

verifyRaiseMethod :: FinishedMethod -> Either String ()
verifyRaiseMethod method = do
  (stack, _) <- runStack (Right ([], ())) (fmCode method)
  unlessEither (null stack) "raise method leaves operands on the JVM stack"
  finalOp <- expectLastOp (fmCode method)
  unlessEither (finalOp == FIReturn)
    "raise method must return its bridge status immediately"
  where
    -- Strict left fold over the code sequence (INV-QUAL-004): the
    -- lazy @foldl@ stays banned, so the accumulator is forced with
    -- @seq@ at every operation exactly as @foldl'@ would.
    runStack acc [] = acc
    runStack acc (op : ops) =
      let acc' = step acc op
      in acc' `seq` runStack acc' ops
    step prior op = do
      (stack, locals) <- prior
      case op of
        FLabel _ -> emptyStack stack >> Right (stack, locals)
        FLoadRef _ -> Right (RefValue : stack, locals)
        FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;" -> do
          rest <- popTypes [RefValue] stack
          Right (RefArrayValue : rest, locals)
        FLdcInt _ -> Right (IntValue : stack, locals)
        FArrayLoad -> do
          rest <- popTypes [IntValue, RefArrayValue] stack
          Right (RefValue : rest, locals)
        FInvokeStatic "ghcjvm.rts.RaiseOps" "raise" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" -> do
          rest <- popTypes [RefValue, RefValue] stack
          Right (IntValue : rest, locals)
        FIReturn -> do
          rest <- popTypes [IntValue] stack
          emptyStack rest
          Right (rest, locals)
        bad -> Left ("unexpected raise emitter operation: " ++ show bad)
    popTypes expected values =
      if take (length expected) values == expected
        then Right (drop (length expected) values)
        else Left ("operand stack mismatch: expected " ++ show expected ++ " at top, got " ++ show values)
    emptyStack values = unlessEither (null values) ("expected empty stack, got " ++ show values)

unlessEither :: Bool -> String -> Either String ()
unlessEither True _ = Right ()
unlessEither False message = Left message
