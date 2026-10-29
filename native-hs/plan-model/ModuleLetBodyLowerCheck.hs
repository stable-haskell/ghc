-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Positive/refusal checks for the source-bounded let-body lowering plan.
module Main (main) where

import Control.Monad (unless)
import Jstg.Ast
  ( AstArg (AstLitArg, AstVar)
  , AstBind (AstBind)
  , AstDoc
  , AstExpr (AstLet, AstLetNoEscape)
  , AstIdent (identModule, identName, identOrdinal)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstRhs (AstClosure)
  , astItems
  , binderIdent
  , closureBody
  , repSpelling
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleLetBodyLower
  ( LetBody (LetApply, LetBind)
  , LocalBinding (LocalBinding)
  , LocalValue (LocalConstructor, LocalThunk)
  , ThunkAllocation (OrdinaryThunkCell)
  , lowerModuleLetBody
  )
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  let path = case argv of
        (candidate : _) -> candidate
        _ -> "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
  raw <- readFile path
  doc <- case parseJson raw >>= readAstDoc of
    Left why -> ioError (userError ("cgrun005 JSTG refused: " ++ why))
    Right parsed -> pure parsed
  entryBody <- mainSatBody doc
  positiveCapturedShape entryBody
  refusalShapes entryBody
  putStrLn "ModuleLetBodyLowerCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

mainSatBody :: AstDoc -> IO AstExpr
mainSatBody doc = case
  [rhs | AstBindGroup _ binds <- astItems doc
       , AstBind binder rhs@AstClosure{} <- binds
       , identName (binderIdent binder) == "main_sat"] of
  [rhs@AstClosure{}] -> pure (closureBody rhs)
  _ -> ioError (userError "captured document must have one Main.main_sat closure")

positiveCapturedShape :: AstExpr -> IO ()
positiveCapturedShape body = do
  lowered <- case lowerModuleLetBody body of
    Left why -> ioError (userError ("captured let body refused: " ++ why))
    Right value -> pure value
  let bindings = collectBindings lowered
      ordinals = [identOrdinal (binderIdent binder) | LocalBinding binder _ <- bindings]
      constructors = [value | LocalBinding _ value@LocalConstructor{} <- bindings]
      thunks = [value | LocalBinding _ value@LocalThunk{} <- bindings]
      thunkEntryOrdinals = [identOrdinal entry | LocalThunk entry _ _ _ _ _ _ _ _ <- thunks]
      calls = collectCalls lowered
      constructorValues = mapMaybeInt constructors
  assert "the let chain retains local binder ordinals 0..7"
    (ordinals == map Just [0 .. 7])
  assert "the chain retains the five boxed integer constructor RHSs in source order"
    (constructorValues == ["6", "4", "32767", "2", "1"])
  assert "the local arithmetic thunks stay updatable, current-CCS, nullary and closed"
    (length thunks == 3 && all closedThunk thunks
      && thunkEntryOrdinals == map Just [1, 3, 5])
  assert "each local thunk requires an ordinary dynamic cell keyed by its local entry identity"
    (all ordinaryThunkCell thunks)
  assert "the dictionary calls preserve the four source arithmetic operations and local operands"
    (calls == [
      ("GHC.Internal.Num", "+", [("$fNumInt", Nothing), ("main_sat", Just 7), ("main_sat", Just 6)]),
      ("GHC.Internal.Num", "+", [("$fNumInt", Nothing), ("main_sat", Just 5), ("main_sat", Just 4)]),
      ("GHC.Internal.Num", "-", [("$fNumInt", Nothing), ("main_sat", Just 3), ("main_sat", Just 2)]),
      ("GHC.Internal.Num", "*", [("$fNumInt", Nothing), ("main_sat", Just 1), ("main_sat", Just 0)])])

closedThunk :: LocalValue -> Bool
closedThunk value = case value of
  LocalThunk _ OrdinaryThunkCell "updatable" "current" [] [] _ [rep] Nothing ->
    repSpelling rep == "lifted"
  _ -> False

ordinaryThunkCell :: LocalValue -> Bool
ordinaryThunkCell value = case value of
  LocalThunk _ OrdinaryThunkCell _ _ _ _ _ _ _ -> True
  _ -> False

mapMaybeInt :: [LocalValue] -> [String]
mapMaybeInt values = [value | LocalConstructor _ con [AstLitArg (NumberLiteral "int" value)] _ <- values,
                               identName con == "I#"]

collectBindings :: LetBody -> [LocalBinding]
collectBindings body = case body of
  LetApply _ _ -> []
  LetBind binding@(LocalBinding _ value) rest ->
    binding : nested value ++ collectBindings rest
  where
    nested value = case value of
      LocalConstructor{} -> []
      LocalThunk _ _ _ _ _ _ closureBody_ _ _ -> collectBindings closureBody_

collectCalls :: LetBody -> [(String, String, [(String, Maybe Integer)])]
collectCalls body = case body of
  LetApply fun args -> [(moduleName fun, identName fun, map argIdentity args)]
  LetBind (LocalBinding _ value) rest -> nested value ++ collectCalls rest
  where
    nested value = case value of
      LocalConstructor{} -> []
      LocalThunk _ _ _ _ _ _ closureBody_ _ _ -> collectCalls closureBody_
    moduleName ident = maybe "" id (identModule ident)
    argIdentity argument = case argument of
      AstVar ident -> (identName ident, identOrdinal ident)
      AstLitArg _ -> ("<literal>", Nothing)

refusalShapes :: AstExpr -> IO ()
refusalShapes body = case body of
  AstLet False [firstBind] tailBody -> do
    assert "recursive let refuses" (isLeft (lowerModuleLetBody (AstLet True [firstBind] tailBody)))
    assert "multi-binding let group refuses" (isLeft (lowerModuleLetBody (AstLet False [firstBind, firstBind] tailBody)))
    assert "let-no-escape refuses" (isLeft (lowerModuleLetBody (AstLetNoEscape False [firstBind] tailBody)))
    assert "captured body is a real let input" (not (isLeft (lowerModuleLetBody body)))
  _ -> ioError (userError "captured entry lost its expected outer singleton let")
