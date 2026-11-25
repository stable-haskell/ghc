-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-shape matcher check against the retained real 9.14 capture.
--
-- Provenance: Main.hs SHA256 c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed;
-- frontend SHA256 830f1a5cf992ac09a87cc66704d3f94169e93b255438e7ce8f9bee4a9d0ce63e;
-- captured JSTG SHA256 05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea.
-- This checks AST shape only. It does not admit a plan or establish a frame ABI.
-- Run from the repository root so the fixture path is explicit.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import IntNonTailCallShape
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (WantedWorker (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

capturedBytes :: Int
capturedBytes = 8713

wantedCaller :: WantedWorker
wantedCaller = WantedWorker "main" "Main" "rawCaller" "v"

global :: String -> AstIdent
global name = AstIdent BindingEntity (Just "main") (Just "Main")
  "v" name Nothing Nothing

local :: String -> AstIdent
local name = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just 0)

expectedFacts :: IntNonTailCallFacts
expectedFacts = IntNonTailCallFacts
  (global "rawCaller") (local "x") (local "y") (global "rawCallee")
  (local "y") (local "r")

namedTop :: String -> AstDoc -> Maybe (Bool, [AstBind])
namedTop name doc = case
  [ (recursive, binds)
  | AstBindGroup recursive binds <- astItems doc
  , any (matches . binderIdent . bindBinder) binds
  ] of
    [found] -> Just found
    _ -> Nothing
  where
    matches ident = identName ident == name && identUnit ident == Just "main"
      && identModule ident == Just "Main" && identNamespace ident == "v"
    bindBinder (AstBind binder _) = binder

alterTop :: String -> (Bool -> [AstBind] -> (Bool, [AstBind])) -> AstDoc -> AstDoc
alterTop name change doc = doc {astItems = map alterItem (astItems doc)}
  where
    matches binder = let ident = binderIdent binder in
      identName ident == name && identUnit ident == Just "main"
        && identModule ident == Just "Main" && identNamespace ident == "v"
    alterItem (AstBindGroup recursive binds)
      | any (matches . bindBinder) binds =
          let (nextRecursive, nextBinds) = change recursive binds
          in AstBindGroup nextRecursive nextBinds
      | otherwise = AstBindGroup recursive binds
    alterItem item = item
    bindBinder (AstBind binder _) = binder

alterCaller :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
alterCaller change = alterTop "rawCaller" $ \recursive binds ->
  (recursive, map update binds)
  where
    update binding@(AstBind binder rhs)
      | identName (binderIdent binder) == "rawCaller" = AstBind binder (change rhs)
      | otherwise = binding

alterCallerBody :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
alterCallerBody change = alterCaller $ \rhs -> case rhs of
  closure@AstClosure {} -> closure {closureBody = change (closureBody closure)}
  other -> other

alterCallee :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
alterCallee change = alterTop "rawCallee" $ \recursive binds ->
  (recursive, map update binds)
  where
    update binding@(AstBind binder rhs)
      | identName (binderIdent binder) == "rawCallee" = AstBind binder (change rhs)
      | otherwise = binding

changeCall :: ([AstArg] -> [AstArg]) -> AstExpr -> AstExpr
changeCall change expression = case expression of
  AstCase (AstApp target arguments) binder altType alternatives ->
    AstCase (AstApp target (change arguments)) binder altType alternatives
  other -> other

changeCallTarget :: (AstIdent -> AstIdent) -> AstExpr -> AstExpr
changeCallTarget change expression = case expression of
  AstCase (AstApp target arguments) binder altType alternatives ->
    AstCase (AstApp (change target) arguments) binder altType alternatives
  other -> other

changeCaseBinder :: (AstBinder -> AstBinder) -> AstExpr -> AstExpr
changeCaseBinder change expression = case expression of
  AstCase scrut binder altType alternatives ->
    AstCase scrut (change binder) altType alternatives
  other -> other

changeContinuation :: (AstExpr -> AstExpr) -> AstExpr -> AstExpr
changeContinuation change expression = case expression of
  AstCase scrut binder altType [AstAlt DefaultAlt [] continuation] ->
    AstCase scrut binder altType [AstAlt DefaultAlt [] (change continuation)]
  other -> other

appendGroup :: String -> AstDoc -> AstDoc
appendGroup name doc = case namedTop name doc of
  Just (recursive, binds) -> doc
    {astItems = astItems doc ++ [AstBindGroup recursive binds]}
  Nothing -> doc

appendOtherUnitDecoy :: String -> AstDoc -> AstDoc
appendOtherUnitDecoy name doc = case namedTop name doc of
  Just (recursive, binds) -> doc
    {astItems = astItems doc ++ [AstBindGroup recursive (map changeBinder binds)]}
  Nothing -> doc
  where
    changeBinder (AstBind binder rhs) =
      let ident = binderIdent binder
      in AstBind (binder {binderIdent = ident {identUnit = Just "other"}}) rhs

dropGroup :: String -> AstDoc -> AstDoc
dropGroup name doc = doc {astItems = filter keep (astItems doc)}
  where
    keep (AstBindGroup _ binds) = not (any matches binds)
    keep _ = True
    matches (AstBind binder _) = identName (binderIdent binder) == name
      && identUnit (binderIdent binder) == Just "main"
      && identModule (binderIdent binder) == Just "Main"

changeCaseArms :: AstDoc -> AstDoc
changeCaseArms = alterCallerBody $ \expression -> case expression of
  AstCase scrut binder altType alternatives ->
    AstCase scrut binder altType (alternatives ++ alternatives)
  other -> other

nestedContinuation :: AstDoc -> AstDoc
nestedContinuation = alterCallerBody $ changeContinuation $ \_ ->
  AstCase (AstLit (NumberLiteral "int" "0"))
    (AstBinder (local "nested") [AstRep "int"] Nothing)
    (PrimAlt (AstRep "int"))
    [AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "1"))]

checks :: AstDoc -> [(String, Bool)]
checks doc =
  [ ("captured caller/callee identities and local ordinals", matchIntNonTailCallShape wantedCaller doc == Right expectedFacts)
  , ("same short names in another unit do not alias selected identities",
      matchIntNonTailCallShape wantedCaller (appendOtherUnitDecoy "rawCaller"
        (appendOtherUnitDecoy "rawCallee" doc)) == Right expectedFacts)
  , ("duplicate caller full identity refuses", isLeft (matchIntNonTailCallShape wantedCaller (appendGroup "rawCaller" doc)))
  , ("caller in a multi-binding group refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterTop "rawCaller" (\_ binds -> (False, binds ++ binds)) doc)))
  , ("recursive caller group refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterTop "rawCaller" (\_ binds -> (True, binds)) doc)))
  , ("missing caller refuses", isLeft (matchIntNonTailCallShape wantedCaller (dropGroup "rawCaller" doc)))
  , ("duplicate callee full identity refuses", isLeft (matchIntNonTailCallShape wantedCaller (appendGroup "rawCallee" doc)))
  , ("missing called callee refuses", isLeft (matchIntNonTailCallShape wantedCaller (dropGroup "rawCallee" doc)))
  , ("callee call target must retain its complete global identity", isLeft
      (matchIntNonTailCallShape wantedCaller
        (alterCallerBody (changeCallTarget (\target -> target {identUnit = Nothing})) doc)))
  , ("foreign callee target refuses", isLeft
      (matchIntNonTailCallShape wantedCaller
        (alterCallerBody (changeCallTarget (\target -> target {identUnit = Just "other"})) doc)))
  , ("call must pass second caller formal", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallerBody (changeCall (const [AstVar (local "x")])) doc)))
  , ("continuation operand order is exact", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallerBody (changeContinuation (\expression -> case expression of
        AstOp operation arguments reps tycon -> AstOp operation (reverse arguments) reps tycon
        other -> other)) doc)))
  , ("unsupported continuation operation refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallerBody (changeContinuation (\expression -> case expression of
        AstOp _ arguments reps tycon -> AstOp (PrimOp "-#") arguments reps tycon
        other -> other)) doc)))
  , ("extra case alternatives refuse", isLeft (matchIntNonTailCallShape wantedCaller (changeCaseArms doc)))
  , ("nested continuation case refuses", isLeft (matchIntNonTailCallShape wantedCaller (nestedContinuation doc)))
  , ("case binder must retain local Int# representation", isLeft
      (matchIntNonTailCallShape wantedCaller (alterCallerBody
        (changeCaseBinder (\binder -> binder {binderReps = [AstRep "addr"]})) doc)))
  , ("wrong caller result representation refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCaller (\rhs -> case rhs of
        closure@AstClosure {} -> closure {closureTypeReps = Just [AstRep "word"]}
        other -> other) doc)))
  , ("void, address, and lifted-reference results refuse", all (\rep -> isLeft (matchIntNonTailCallShape wantedCaller
      (alterCaller (\rhs -> case rhs of
        closure@AstClosure {} -> closure {closureTypeReps = Just [AstRep rep]}
        other -> other) doc))) ["void", "addr", "lifted"])
  , ("address and lifted-reference formals refuse", all (\rep -> isLeft (matchIntNonTailCallShape wantedCaller
      (alterCaller (\rhs -> case rhs of
        closure@AstClosure {closureArgs = [firstArg, callArg]} ->
          closure {closureArgs = [firstArg {binderReps = [AstRep rep]}, callArg]}
        other -> other) doc))) ["addr", "lifted"])
  , ("captured caller refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCaller (\rhs -> case rhs of
        closure@AstClosure {} -> closure {closureFree = [local "hidden"]}
        other -> other) doc)))
  , ("callee capture refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallee (\rhs -> case rhs of
        closure@AstClosure {} -> closure {closureFree = [local "hidden"]}
        other -> other) doc)))
  , ("callee must add canonical Int# one", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallee (\rhs -> case rhs of
        closure@AstClosure {closureBody = AstOp operation arguments reps tycon} ->
          closure {closureBody = AstOp operation
            (take 1 arguments ++ [AstLitArg (NumberLiteral "int" "2")]) reps tycon}
        other -> other) doc)))
  , ("unsupported callee operation refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallee (\rhs -> case rhs of
        closure@AstClosure {closureBody = AstOp _ arguments reps tycon} ->
          closure {closureBody = AstOp (PrimOp "unsupportedInt#") arguments reps tycon}
        other -> other) doc)))
  , ("callee arity must be unary", isLeft (matchIntNonTailCallShape wantedCaller
      (alterCallee (\rhs -> case rhs of
        closure@AstClosure {closureArgs = [argument]} -> closure {closureArgs = [argument, argument]}
        other -> other) doc)))
  , ("wrong module identity refuses", isLeft (matchIntNonTailCallShape wantedCaller
      (doc {astModule = "Other"})))
  ]

main :: IO ()
main = do
  contents <- readFile "native-hs/plan/fixtures/plan-int-nontail-call/single-word/Main.jstg.json"
  unless (length contents == capturedBytes) $ do
    hPutStrLn stderr "retained capture byte length differs"
    exitFailure
  doc <- case parseJson contents >>= readAstDoc of
    Left why -> hPutStrLn stderr ("retained capture parse failed: " ++ why) >> exitFailure
    Right parsed -> pure parsed
  let allChecks = checks doc
      failed = [name | (name, ok) <- allChecks, not ok]
  unless (null failed) (mapM_ (hPutStrLn stderr) failed >> exitFailure)
  unless (length [() | (_, ok) <- allChecks, ok] == length allChecks) $ do
    hPutStrLn stderr "matcher check accounting mismatch"
    exitFailure
  putStrLn ("non-tail source-shape checks passed: " ++ show (length allChecks))
