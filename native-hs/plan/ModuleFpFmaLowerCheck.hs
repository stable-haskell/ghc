-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-shape and emitted-method checks for scalar FMA lowering.
module Main (main) where

import Control.Monad (unless)
import System.Environment (getArgs)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (fmBinding, fmCode, fmInfos, fmOwner)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  , decodeFinishedMethod
  , validateFinishedMethod
  )
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import ModuleFpFmaLower
import ModuleRequest

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      checkFloat
      checkDouble
      checkOtherPrimops
      refusalChecks
      putStrLn "ModuleFpFmaLowerCheck: focused checks passed"
    ["--actual-worker-library", docPath, requestPath, envelopePath] ->
      checkActualWorkerLibrary ["fmaFloat", "fmaDouble"] docPath requestPath envelopePath
    ["--actual-worker-library-all8", docPath, requestPath, envelopePath] ->
      checkActualWorkerLibrary allWorkerNames docPath requestPath envelopePath
    _ -> ioError (userError "usage: ModuleFpFmaLowerCheck [--actual-worker-library[-all8] JSTG REQUEST ENVELOPE]")

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

data Fixture = Fixture AstDoc ModuleRequest RefBodyAlt

fixture :: String -> String -> Fixture
fixture modul op = Fixture doc request alt
  where
    rep = if op `elem` floatPrimops then "float" else "double"
    entry = LM.Identity "binding" "test-unit" modul "workerFma" "v" (Just 17) Nothing
    full ident = AstIdent BindingEntity (Just "test-unit") (Just modul) "v" ident Nothing (Just 17)
    local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
    formals =
      [ AstBinder (local "lhs" 0) [AstRep rep] Nothing
      , AstBinder (local "factor" 1) [AstRep rep] Nothing
      , AstBinder (local "addend" 2) [AstRep rep] Nothing
      ]
    args = map (AstVar . binderIdent) formals
    rhs = AstClosure "reentrant" "current" [] formals
      (AstOp (PrimOp op) args [AstRep rep] Nothing) (Just [AstRep rep]) Nothing
    doc = AstDoc "2.2-draft" "test-unit" modul []
      [AstBindGroup False [AstBind (AstBinder (full "workerFma") [AstRep "lifted"] Nothing) rhs]]
      [] [] []
    alt = RefBodyAlt entry 7 Function 3 7 [] [] (replicate 3 rep) [rep]
    binding = ModuleBinding entry LM.KindFunction (Just 7) (Just 3)
      (Just (replicate 3 rep)) (Just [rep]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b7.info" (replicate 3 rep) [] Nothing))
    request = ModuleRequest "test-unit" modul (replicate 64 'a') (replicate 64 'b')
      [entry] Nothing [] [] [] [] [] [binding] [entry] [] [] [alt]

floatPrimops :: [String]
floatPrimops = ["fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#"]

allWorkerNames :: [String]
allWorkerNames =
  [ "fmaFloat", "fmsubFloat", "fnmaddFloat", "fnmsubFloat"
  , "fmaDouble", "fmsubDouble", "fnmaddDouble", "fnmsubDouble"
  ]

checkOtherPrimops :: IO ()
checkOtherPrimops = mapM_ checkOne
  [ ("fmsubFloat#", "float", [6])
  , ("fnmaddFloat#", "float", [2])
  , ("fnmsubFloat#", "float", [2,6])
  , ("fmsubDouble#", "double", [6])
  , ("fnmaddDouble#", "double", [2])
  , ("fnmsubDouble#", "double", [2,6])
  ]
  where
    checkOne (op, rep, slots) = case fixture "FmaVariants.Worker" op of
      Fixture doc req alt -> case lowerFpFmaMethod doc req alt of
        Left err -> ioError (userError (op ++ " lowering refused: " ++ err))
        Right method -> do
          assert (op ++ " source shape matches the expected Float#/Double# primitive")
            (fpFmaShape doc (rbaIdent alt))
          assert (op ++ " emits a valid stack and locals stream")
            (verifyFmaMethod method == Right ())
          assert (op ++ " passes FinishedMethod validation") (validateMethod method == Right ())
          let descriptor = if rep == "float" then "(FFF)F" else "(DDD)D"
              invocation = FInvokeStatic "java.lang.Math" "fma" descriptor
              badDescriptor = FInvokeStatic "java.lang.Math" "fma" "()V"
              badOwner = FInvokeStatic "java.lang.Runtime" "fma" descriptor
          assert (op ++ " refuses the wrong fused descriptor")
            (validateMethod (replaceOp invocation badDescriptor method) /= Right ())
          assert (op ++ " refuses the wrong fused-call owner")
            (validateMethod (replaceOp invocation badOwner method) /= Right ())
          let actualToggles = take (4 * length slots) (drop 16 (fmCode method))
              expectedToggles = concatMap (toggle rep) slots
          assert (op ++ " toggles only the source-defined operand signs: "
            ++ show actualToggles ++ " /= " ++ show expectedToggles)
            (actualToggles == expectedToggles)
          assert (op ++ " uses the fixed fused Math.fma overload exactly once")
            (count (FInvokeStatic "java.lang.Math" "fma"
              (if rep == "float" then "(FFF)F" else "(DDD)D")) (fmCode method) == 1)
          assert (op ++ " retains W3/R0 and RETURN2")
            (case fmInfos method of
               [MethodInfo _ Function _ 3 3 0 0 0 False] ->
                 verifyFmaMethod method == Right () && endsReturn (fmCode method)
               _ -> False)
    toggle rep slot =
      [ FLoadWord slot
      , FLdcLong (if rep == "float" then 0x80000000 else -9223372036854775808)
      , FLXor
      , FStoreWord slot
      ]

checkActualWorkerLibrary :: [String] -> FilePath -> FilePath -> FilePath -> IO ()
checkActualWorkerLibrary expectedNames docPath requestPath envelopePath = do
  docText <- readFile docPath
  requestText <- readFile requestPath
  envelopeText <- readFile envelopePath
  docValue <- either (ioError . userError) pure (parseJson docText)
  doc <- either (ioError . userError) pure (readAstDoc docValue)
  requestValue <- either (ioError . userError) pure (parseJson requestText)
  request <- either (ioError . userError) pure (decodeModuleRequest requestValue)
  either (ioError . userError) pure (validateSourceModuleRequest doc request)
  envelopeValue <- either (ioError . userError) pure (parseJson envelopeText)
  envelopeMethods <- case envelopeValue of
    JObj fields -> do
      assert "actual envelope module matches the request"
        (lookup "unit" fields == Just (JStr (mrUnit request))
          && lookup "module" fields == Just (JStr (mrModule request)))
      assert "actual envelope hashes match the request"
        (lookup "doc_sha256" fields == Just (JStr (mrDocHash request))
          && lookup "source_sha256" fields == Just (JStr (mrSrcHash request)))
      case lookup "methods" fields of
        Just (JArr values) -> either (ioError . userError) pure
          (mapM (decodeFinishedMethod "envelope.methods[]") values)
        _ -> ioError (userError "actual envelope lacks its finished methods")
    _ -> ioError (userError "actual envelope is not a JSON object")
  let alts = [alt | alt <- mrBodyAlts request, fpFmaShape doc (rbaIdent alt)]
      names = map (LM.identName . rbaIdent) alts
  assert "actual worker request contains exactly its direct source FMA workers"
    (names == expectedNames)
  methods <- either (ioError . userError) pure
    (mapM (lowerFpFmaMethod doc request) alts)
  assert "actual envelope methods equal the source-bound helper output"
    (methods == envelopeMethods)
  let provided = map mbId (mrBindings request)
      labels = [(rbaIdent alt, rbaLabel alt) | alt <- alts]
      validate method = either (ioError . userError) pure
        (validateFinishedMethod provided labels methods method)
  mapM_ validate methods
  mapM_ validate envelopeMethods
  putStrLn ("ModuleFpFmaLowerCheck: actual source/request/envelope bindings passed for " ++ show names)

checkFloat :: IO ()
checkFloat = case fixture "Worker" "fmaddFloat#" of
  Fixture doc req alt -> do
    assert "Float# source shape accepts a non-Main module and generated worker name"
      (fpFmaShape doc (rbaIdent alt))
    case lowerFpFmaMethod doc req alt of
      Left err -> ioError (userError ("Float# lowering refused: " ++ err))
      Right method -> do
        assert "Float# emitted stack and local types are valid" (verifyFmaMethod method == Right ())
        assert "Float# emitted method passes the admitted finished-method validator"
          (validateMethod method == Right ())
        assert "Float# wrong Math.fma descriptor is refused"
          (validateMethod (replaceOp (FInvokeStatic "java.lang.Math" "fma" "(FFF)F")
            (FInvokeStatic "java.lang.Math" "fma" "(FF)F") method) /= Right ())
        assert "Float# wrong Math.fma owner is refused"
          (validateMethod (replaceOp (FInvokeStatic "java.lang.Math" "fma" "(FFF)F")
            (FInvokeStatic "java.lang.Runtime" "fma" "(FFF)F") method) /= Right ())
        assert "Float# returns its caller continuation, not CONTINUE"
          (verifyFmaMethod (method { fmCode = replaceReturn 0 (fmCode method) }) /= Right ())
        assert "Float# entry info is W3/R0" (fmInfos method == [MethodInfo 7 Function "b7" 3 3 0 0 0 False])
        assert "Float# owner follows source module" (fmOwner method == "hs/test-unit/Worker")
        assert "Float# output remains zero-extended raw bits in W0"
          (drop (length (fmCode method) - 7) (fmCode method)
            == [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0,
                FLoadWord 2, FArrayStoreLong, FLdcInt 2, FIReturn])
        assert "Float# uses one fused Java operation and the raw-bit lane"
          (count (FInvokeStatic "java.lang.Math" "fma" "(FFF)F") (fmCode method) == 1
            && FFMul `notElem` fmCode method && FFAdd `notElem` fmCode method
            && FInvokeStatic "java.lang.Float" "floatToRawIntBits" "(F)I" `elem` fmCode method
            && map (\slot -> count (FLoadWord slot) (fmCode method)) [2,4,6] == [2,1,1]
            && count (FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F") (fmCode method) == 3)

checkDouble :: IO ()
checkDouble = case fixture "Numeric.Worker" "fmaddDouble#" of
  Fixture doc req alt -> case lowerFpFmaMethod doc req alt of
    Left err -> ioError (userError ("Double# lowering refused: " ++ err))
    Right method -> do
      assert "Double# emitted stack and local types are valid" (verifyFmaMethod method == Right ())
      assert "Double# emitted method passes the admitted finished-method validator"
        (validateMethod method == Right ())
      assert "Double# wrong Math.fma descriptor is refused"
        (validateMethod (replaceOp (FInvokeStatic "java.lang.Math" "fma" "(DDD)D")
          (FInvokeStatic "java.lang.Math" "fma" "(DD)D") method) /= Right ())
      assert "Double# wrong Math.fma owner is refused"
        (validateMethod (replaceOp (FInvokeStatic "java.lang.Math" "fma" "(DDD)D")
          (FInvokeStatic "java.lang.Runtime" "fma" "(DDD)D") method) /= Right ())
      assert "Double# returns its caller continuation, not CONTINUE"
        (verifyFmaMethod (method { fmCode = replaceReturn 0 (fmCode method) }) /= Right ())
      assert "Double# owner follows non-Main source module"
        (fmOwner method == "hs/test-unit/Numeric/Worker")
      assert "Double# uses exact fused primitive and raw-long path"
        (count (FInvokeStatic "java.lang.Math" "fma" "(DDD)D") (fmCode method) == 1
          && FDMul `notElem` fmCode method && FDAdd `notElem` fmCode method
          && FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D" `elem` fmCode method
          && FInvokeStatic "java.lang.Double" "doubleToRawLongBits" "(D)J" `elem` fmCode method
          && map (\slot -> count (FLoadWord slot) (fmCode method)) [2,4,6] == [2,1,1]
          && count (FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D") (fmCode method) == 3)

refusalChecks :: IO ()
refusalChecks = case fixture "Worker" "fmaddFloat#" of
  Fixture doc req alt -> do
    assert "wrong full entry identity refuses"
      (not (fpFmaShape doc (LM.Identity "binding" "test-unit" "Worker" "other" "v" (Just 17) Nothing)))
    assert "wrong global result representation refuses" (isLeft (lowerFpFmaMethod doc req
      (alt { rbaResultReps = ["double"] })))
    assert "placement disagreement refuses" (isLeft (lowerFpFmaMethod doc
      (req { mrBindings = map (\binding -> binding { mbLabel = Just 8 }) (mrBindings req) }) alt))
    let altered = replaceBody doc (AstOp (PrimOp "fmaddFloat#")
          [AstVar (localArg 1), AstVar (localArg 0), AstVar (localArg 2)] [AstRep "float"] Nothing)
    assert "reordered source operands refuse" (not (fpFmaShape altered (rbaIdent alt)))
    let duplicateSource = doc { astItems = astItems doc ++ astItems doc }
    assert "duplicate full source binding identity refuses" (not (fpFmaShape duplicateSource (rbaIdent alt)))
  where
    localArg :: Integer -> AstIdent
    localArg ordinal = AstIdent BindingEntity Nothing Nothing "v"
      (argName ordinal) Nothing (Just ordinal)
    -- Total: the only call sites pass 0..2, so the fallback never fires.
    argName :: Integer -> String
    argName 0 = "lhs"
    argName 1 = "factor"
    argName _ = "addend"

replaceBody :: AstDoc -> AstExpr -> AstDoc
replaceBody doc body = doc
  { astItems = map replaceItem (astItems doc) }
  where
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder (rhs { closureBody = body })]
    replaceItem item = item

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

-- | Total terminal-return probe: the same verdict as the old partial
-- @last@ comparison, without crashing on empty code.
endsReturn :: [FinishedOp] -> Bool
endsReturn code = case reverse code of
  FIReturn : _ -> True
  _ -> False

replaceReturn :: Int -> [FinishedOp] -> [FinishedOp]
replaceReturn status code = case reverse code of
  FIReturn : FLdcInt _ : rest -> reverse rest ++ [FLdcInt status, FIReturn]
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

data StackType = IntValue | LongValue | RefValue | LongArrayValue | FloatValue | DoubleValue
  deriving (Eq, Show)

verifyFmaMethod :: FinishedMethod -> Either String ()
verifyFmaMethod method = do
  (stack, initialized) <- runSteps (fmCode method)
  unlessEither (null stack) "FMA method leaves operands on the JVM stack"
  unlessEither (take 2 (reverse (fmCode method)) == [FIReturn, FLdcInt 2])
    "FMA method must return Abi.RETURN after writing W0"
  unlessEither (initialized == [2,4,6]) "FMA method did not initialize exactly its three W formals"
  where
    -- Total: explicit strict recursion over the emitter operations (no lazy 'foldl').
    runSteps = go (Right ([], []))
      where
        go acc [] = acc
        go acc (op : rest) =
          let acc' = step acc op
          in acc' `seq` go acc' rest
    step prior op = do
      (stack, locals) <- prior
      case op of
        FLabel _ -> emptyStack stack >> Right (stack, locals)
        FLoadRef 1 -> Right (RefValue : stack, locals)
        FGetField "ghcjvm.rts.Fiber" "w" "[J" -> do
          rest <- popTypes [RefValue] stack
          Right (LongArrayValue : rest, locals)
        FLdcInt _ -> Right (IntValue : stack, locals)
        FLdcLong _ -> Right (LongValue : stack, locals)
        FArrayLoadLong -> do
          rest <- popTypes [IntValue, LongArrayValue] stack
          Right (LongValue : rest, locals)
        FArrayStoreLong -> popTypes [LongValue, IntValue, LongArrayValue] stack >>= \rest -> Right (rest, locals)
        FLoadWord slot -> do
          unlessEither (slot `elem` locals) ("read of uninitialized word local " ++ show slot)
          Right (LongValue : stack, locals)
        FStoreWord slot -> do
          rest <- popTypes [LongValue] stack
          Right (rest, if slot `elem` locals then locals else locals ++ [slot])
        FL2I -> convert LongValue IntValue stack locals
        FI2L -> convert IntValue LongValue stack locals
        FLAnd -> do
          rest <- popTypes [LongValue, LongValue] stack
          Right (LongValue : rest, locals)
        FLXor -> do
          rest <- popTypes [LongValue, LongValue] stack
          Right (LongValue : rest, locals)
        FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F" -> call [IntValue] FloatValue stack locals
        FInvokeStatic "java.lang.Float" "floatToRawIntBits" "(F)I" -> call [FloatValue] IntValue stack locals
        FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D" -> call [LongValue] DoubleValue stack locals
        FInvokeStatic "java.lang.Double" "doubleToRawLongBits" "(D)J" -> call [DoubleValue] LongValue stack locals
        FInvokeStatic "java.lang.Math" "fma" "(FFF)F" -> call [FloatValue, FloatValue, FloatValue] FloatValue stack locals
        FInvokeStatic "java.lang.Math" "fma" "(DDD)D" -> call [DoubleValue, DoubleValue, DoubleValue] DoubleValue stack locals
        FIReturn -> do
          rest <- popTypes [IntValue] stack
          emptyStack rest
          Right (rest, locals)
        bad -> Left ("unexpected FMA emitter operation: " ++ show bad)
    convert input output stack locals = do
      rest <- popTypes [input] stack
      Right (output : rest, locals)
    call args result stack locals = do
      rest <- popTypes args stack
      Right (result : rest, locals)
    popTypes expected values =
      if take (length expected) values == expected
        then Right (drop (length expected) values)
        else Left ("operand stack mismatch: expected " ++ show expected ++ " at top, got " ++ show values)
    emptyStack values = unlessEither (null values) ("expected empty stack, got " ++ show values)

unlessEither :: Bool -> String -> Either String ()
unlessEither True _ = Right ()
unlessEither False message = Left message
