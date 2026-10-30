-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived controls for the closed literal-CAF family.
--
-- Positives run against the actual pinned cgrun010 capture: the real
-- @main_sat@ entry must admit the shape, prove two @I#@ literals, and
-- expose the saturated @(+)@ tail. Negatives mutate that real entry one
-- lane at a time; constructor-table negatives drop or duplicate the @I#@
-- row and must refuse through the plan proof. Non-interference pins run
-- against the real 008 and 009
-- captures: no existing accepted entry may admit the shape. Emission
-- lowering is not exercised here; it runs at the producer stage against a
-- real request.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod (InfoKind (..), miFormalArity, miKind)
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleRefCaseLower (caseMethodInfos, caseResumeLayout, caseShape)
import ModuleClosedLiteralCafPlan

main :: IO ()
main = do
  doc010 <- readDoc "tests/e2e/fixtures/upstream-cgrun010/Main.jstg.json"
  doc008 <- readDoc "tests/e2e/fixtures/upstream-cgrun008/Main.jstg.json"
  doc009 <- readDoc "tests/e2e/fixtures/upstream-cgrun009/Main.jstg.json"
  let entry = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
  assert "actual 010 main_sat admits the literal CAF shape"
    (closedLiteralCafShape doc010 entry)
  plan <- right "actual 010 plan" (closedLiteralCafPlan doc010 entry)
  assert "actual 010 plan proves two @I#@ literals 4 then 3"
    (map snd (clcLiterals plan) == [4, 3]
      && map (identOrdinal . binderIdent . fst) (clcLiterals plan) == [Just 0, Just 1])
  plusIdent <- findExternal doc010 "GHC.Internal.Num" "+"
  dictIdent <- findExternal doc010 "GHC.Internal.Num" "$fNumInt"
  assert "actual 010 tail calls the unique lifted @(+)@ with arity 1"
    (clcTailCallee plan == plusIdent && clcTailCalleeArity plan == 1)
  assert "actual 010 tail applies dictionary plus two locals"
    (clcTailArgs plan == [AstVar dictIdent
      , AstVar (localIdent "main_sat" 1), AstVar (localIdent "main_sat" 0)])
  assert "actual 010 refs are the callee plus the dictionary"
    (clcRefs plan == [toIdentity' plusIdent, toIdentity' dictIdent])
  assert "actual 010 entry reserves one slot per local"
    (clcMaxLocals plan == 3 + 2)
  tag <- right "actual 010 I# table proof" (validateIntConstructor doc010)
  assert "actual 010 I# constructor tag is 1" (tag == 1)
  assert "REF lane engages the actual entry" (caseShape doc010 entry)
  assert "actual entry suspends nothing" (caseResumeLayout doc010 entry == Right [])
  infos <- right "actual entry infos" (caseMethodInfos doc010 entry)
  assert "actual entry owns one nullary Thunk info"
    (case infos of [i] -> miKind i == Thunk && miFormalArity i == 0; _ -> False)
  let mains = [i | i <- docBindingIdents doc010, LM.identName i == "main"]
  assert "actual 010 bare-App mains are outside the literal CAF family"
    (not (null mains) && all (not . closedLiteralCafShape doc010) mains)
  assert "cgrun008 admits no literal CAF entry"
    (null [i | i <- docBindingIdents doc008, closedLiteralCafShape doc008 i])
  assert "cgrun009 admits no literal CAF entry"
    (null [i | i <- docBindingIdents doc009, closedLiteralCafShape doc009 i])
  refuses "non-current CCS" "CCS" entry (withFirstConCcs "dont-care" doc010)
  assert "non-current CCS never engages the shape gate"
    (not (closedLiteralCafShape (withFirstConCcs "dont-care" doc010) entry))
  refuses "five-argument tail" "one-to-four" entry (withExtraTailArgs doc010)
  refuses "non-literal I# argument" "non-literal" entry (withVarConArg doc010)
  refuses "multi-binding scope" "singleton" entry (withMultiBind doc010)
  refuses "reentrant update" "updatable" entry (withReentrant doc010)
  refuses "dropped I# constructor row" "unique" entry (withoutIHashRow doc010)
  refuses "duplicated I# constructor row" "duplicated" entry (withDupIHashRow doc010)
  putStrLn "ModuleClosedLiteralCafPlanCheck: actual 010 positives and lane refusals passed; emission lowering UNRUN"
  where
    readDoc path = do
      raw <- readFile path
      value <- right ("actual JSON " ++ path) (parseJson raw)
      right ("actual AST " ++ path) (readAstDoc value)
    findExternal doc modul name = case
      [i | AstExternal i _ _ _ (Just [AstRep "lifted"]) dead <- astExternals doc
         , identModule i == Just modul, identName i == name, dead /= Just True] of
      [i] -> pure i
      _ -> fail ("010 capture lacks unique lifted external: " ++ name)
    localIdent name ord =
      AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)
    toIdentity' v = case toIdentity v of
      Just k -> k
      Nothing -> LM.Identity "binding" "" "" "" "v" Nothing Nothing
    withMainSatBody f doc = doc { astItems = map upd (astItems doc) }
      where
        upd (AstBindGroup rec [AstBind b (AstClosure u c fr ar body reps dead)])
          | binderIdent b == mainSatBinder = AstBindGroup rec
              [AstBind b (AstClosure u c fr ar (f body) reps dead)]
        upd g = g
    mainSatBinder =
      AstIdent BindingEntity (Just "main") (Just "Main") "v" "main_sat" Nothing (Just 0)
    withFirstConCcs ccs = withMainSatBody $ \body -> case body of
      AstLet False [AstBind b (AstConRhs _ con args ticks)] rest ->
        AstLet False [AstBind b (AstConRhs ccs con args ticks)] rest
      _ -> body
    withExtraTailArgs = withMainSatBody appendTailArgs
    appendTailArgs body = case tailArgsOf body of
      Just (fun, args) -> replaceTail body (AstApp fun (args ++ args))
      Nothing -> body
    withVarConArg doc010 = withMainSatBody replaceFirstArg doc010
      where
        x1 = localIdent "main_sat" 1
        replaceFirstArg body = case body of
          AstLet False [AstBind b (AstConRhs ccs con _ ticks)] rest ->
            AstLet False [AstBind b (AstConRhs ccs con [AstVar x1] ticks)] rest
          _ -> body
    withMultiBind doc010 = withMainSatBody mergeBinds doc010
      where
        mergeBinds body = case body of
          AstLet False [bind0] (AstLet False [bind1] rest) ->
            AstLet False [bind0, bind1] rest
          _ -> body
    withoutIHashRow doc = doc { astConstructors = filter (not . isIHashRow) (astConstructors doc) }
    withDupIHashRow doc = doc { astConstructors = astConstructors doc ++ filter isIHashRow (astConstructors doc) }
    isIHashRow (AstConstructor ci _ _ _ _) = toIdentity ci == Just intConstructor
    withReentrant doc010 = doc010 { astItems = map upd (astItems doc010) }
      where
        upd (AstBindGroup rec [AstBind b (AstClosure _ c fr ar body reps dead)])
          | binderIdent b == mainSatBinder = AstBindGroup rec
              [AstBind b (AstClosure "reentrant" c fr ar body reps dead)]
        upd g = g
    tailArgsOf (AstLet False [_] rest) = tailArgsOf rest
    tailArgsOf (AstApp fun args) = Just (fun, args)
    tailArgsOf _ = Nothing
    replaceTail (AstLet False [bind] rest) expr = AstLet False [bind] (replaceTail rest expr)
    replaceTail (AstApp _ _) expr = expr
    replaceTail other _ = other
    refuses label fragment ident doc = case closedLiteralCafPlan doc ident of
      Left msg -> assert (label ++ " refuses with its lane diagnostic") (fragment `isInfixOf` msg)
      Right _ -> fail (label ++ " unexpectedly admitted the literal CAF shape")
    assert label ok = unless ok (fail label)
    right label = either (fail . ((label ++ ": ") ++)) pure
