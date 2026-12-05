-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | One finite captured-word local join, lowered within the selected method.
-- The caller supplies the SAME bounded canonical fully validated AstDoc and
-- compiler-recorded hashes/target binding. Hash assertions are not source proof.
-- No allocation, Java call, safe point, frame or recursive transfer is emitted.
-- Original pinned capture/automatic eligibility/native/JAR remain BET/UNRUN.
module WordJoin (projectWordJoinPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 replaces the quadratic admission idioms of the Word# join
-- projector with single-pass @O(N log N)@ builders: local-identity
-- distinctness uses a strict 'Set' probe instead of @nub@, and closed
-- control tags match with direct equality instead of @`elem`@ filters.
-- Outputs and refusal verdicts are byte-identical.

boundedName :: String -> Bool
boundedName [] = False
boundedName value = length (take 1048577 value) <= 1048576

ordinal :: Maybe Integer -> Bool
ordinal Nothing = True
ordinal (Just n) = n >= 0 && n <= 2147483647

valueIdentity :: Bool -> AstIdent -> Either String ()
valueIdentity top ident = do
  unless (identEntity ident == BindingEntity && identNamespace ident == "v"
      && identParent ident == Nothing && boundedName (identName ident)
      && ordinal (identOrdinal ident)) (Left "invalid complete value identity")
  if top
    then case (identUnit ident, identModule ident) of
      (Just unit, Just modul) | boundedName unit && boundedName modul -> Right ()
      _ -> Left "top identity must be fully qualified"
    else unless (identUnit ident == Nothing && identModule ident == Nothing
        && identOrdinal ident /= Nothing) (Left "formal must be an ordinal-bearing local")

-- Scan the complete bounded top list, including strings, before selecting.
-- Do not accept a prefix, erase an ordinal, or hide an ambiguous short key.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    matches binder = let ident = binderIdent binder in
      identUnit ident == Just (wwUnit wanted) && identModule ident == Just (wwModule wanted)
      && identName ident == wwName wanted && identNamespace ident == wwNs wanted
    add found binder rhs
      | not (matches binder) = Right found
      | otherwise = case (found, rhs) of
          (Nothing, Just body) -> Right (Just (binder, body))
          (Nothing, Nothing) -> Left "wanted worker is a string"
          _ -> Left "wanted qualified worker is ambiguous"
    items :: Int -> Maybe (AstBinder, AstRhs) -> [AstItem]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    items fuel found [] = Right (fuel, found)
    items fuel found (item : rest)
      | fuel <= 0 = Left "typed selection bound exceeded"
      | otherwise = do
          (remaining, selected) <- case item of
            AstString binder _ -> do
              chosen <- add found binder Nothing
              Right (fuel - 1, chosen)
            AstBindGroup recursive binds -> do
              case (recursive, binds) of
                (_, []) -> Left "empty top binding group"
                (False, [_]) -> Right ()
                (False, _) -> Left "nonrecursive group must be a singleton"
                (True, _) -> Right ()
              bindings (fuel - 1) found binds
          items remaining selected rest
    bindings :: Int -> Maybe (AstBinder, AstRhs) -> [AstBind]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    bindings fuel found [] = Right (fuel, found)
    bindings fuel found (AstBind binder rhs : rest)
      | fuel <= 0 = Left "typed selection bound exceeded"
      | otherwise = do
          chosen <- add found binder (Just rhs)
          bindings (fuel - 1) chosen rest

canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = not (null digits)
  && length (take 11 digits) <= 10 && all (\c -> c >= '0' && c <= '9') digits
  && (digits == "0" || take 1 digits /= "0")
  && (length digits < 10 || digits <= "2147483647")
canonicalMethod _ = False

localBinder :: String -> AstBinder -> Either String AstIdent
localBinder rep binder = do
  valueIdentity False (binderIdent binder)
  unless (binderReps binder == [AstRep rep] && binderExported binder == Nothing)
    (Left ("local binder needs exactly [" ++ rep ++ "] and absent exported field"))
  Right (binderIdent binder)

wordOp :: String -> AstIdent -> String -> AstExpr
wordOp name ident number = AstOp (PrimOp name)
  [AstVar ident,AstLitArg (NumberLiteral "word" number)] [AstRep "word"] Nothing

wordEq :: AstIdent -> AstExpr
wordEq ident = AstOp (PrimOp "eqWord#")
  [AstVar ident,AstLitArg (NumberLiteral "word" "0")] [AstRep "int"] Nothing

-- The strict argument computation is source structure, not an inlining guess.
-- The original join and computed argument are matched by complete identities.
checkArm :: AstIdent -> AstIdent -> String -> AstExpr -> Either String AstIdent
checkArm formal join name (AstCase scrut binder (PrimAlt (AstRep "word"))
    [AstAlt DefaultAlt [] (AstApp target [AstVar actual])]) = do
  argument <- localBinder "word" binder
  unless (scrut == wordOp name formal "1")
    (Left "arm must compute its original ordered x plus/minus canonical 1")
  unless (target == join && actual == argument)
    (Left "arm must tail-apply the exact original join to its computed binder")
  Right argument
checkArm _ _ _ _ = Left "arm must be one strict primitive-word DEFAULT case and unary join App"

checkBody :: AstIdent -> AstIdent -> AstExpr -> Either String ()
checkBody x y (AstLetNoEscape False [AstBind joinBinder rhs] body) = do
  join <- localBinder "lifted" joinBinder
  z <- case rhs of
    AstClosure "jumped-to" ccs [captured] [argument] expression (Just [AstRep "word"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          ident <- localBinder "word" argument
          unless (captured == y) (Left "join must capture exactly the original second formal")
          unless (expression == AstOp (PrimOp "plusWord#") [AstVar ident,AstVar y] [AstRep "word"] Nothing)
            (Left "join must add its original unary argument then captured y")
          Right ident
    _ -> Left "join must be jumped-to, nonprofiling, unary Word-result with exactly free=[y]"
  (condition,positive,zero) <- case body of
    AstCase scrut binder (PrimAlt (AstRep "int"))
      [AstAlt DefaultAlt [] no,AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] -> do
        temporary <- localBinder "int" binder
        unless (scrut == wordEq x) (Left "condition must be original eqWord# x canonical word 0")
        noArg <- checkArm x join "plusWord#" no
        yesArg <- checkArm x join "minusWord#" yes
        Right (temporary,noArg,yesArg)
    _ -> Left "join body needs primitive-int DEFAULT-first and canonical 1 alternatives"
  let locals = [x,y,join,z,condition,positive,zero]
  unless (Set.size (Set.fromList (map show locals)) == length locals)
    (Left "original local full binder identities must all be distinct")
checkBody _ _ _ = Left "body must be one nonrecursive singleton let-no-escape"

-- Both arm edges explicitly initialize LONG6 then jump forward. The captured
-- original y stays in LONG4 until the shared join, with no intervening safe point.
joinCode :: [Op]
joinCode =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4
  ,OLLoad 2,OLdcLong 0,OLCmp,OIfeq "zero"
  ,OLLoad 2,OLdcLong 1,OLAdd,OLStore 6,OGoto "join"
  ,OLabel "zero" [0,1,2,4],OLLoad 2,OLdcLong 1,OLSub,OLStore 6,OGoto "join"
  ,OLabel "join" [0,1,2,4,6],OLLoad 6,OLLoad 4,OLAdd,OLStore 8
  ,OALoad 1,OGetField,OLdcInt 0,OLLoad 8,OLAStore,OLdcInt 2,OIReturn]

projectWordJoinPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordJoinPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/"
      ++ map (\c -> if c == '.' then '/' else c) (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top,rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (x,y,body) <- case rhs of
    AstClosure "reentrant" ccs [] [first,second] expression (Just [AstRep "word"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          firstID <- localBinder "word" first
          secondID <- localBinder "word" second
          unless (firstID /= secondID) (Left "top formals must be distinct")
          Right (firstID,secondID,expression)
    _ -> Left "top must be closed nonprofiling reentrant binary Word-result without dead_end"
  checkBody x y body
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl n 2 TyLong | n <- [2,4,6,8]] joinCode admission
  validatePlan plan
  Right plan
