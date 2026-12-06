-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | One finite captured-word local join, lowered within the selected method.
-- The caller supplies the SAME bounded canonical fully validated AstDoc and
-- compiler-recorded hashes/target binding. Hash assertions are not source proof.
-- No allocation, Java call, safe point, frame or recursive transfer is emitted.
-- Original pinned capture/automatic eligibility/native/JAR remain BET/UNRUN.
module IntJoin (projectIntJoinPlan, hasNoDupsOnShow, isReentrantCcs) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- 'AstIdent' is 'Eq'-only upstream, so the duplicate probe keys the
-- 'Set' on the injective 'show' rendering (same verdicts as @nub@).
-- Single strict pass fusing the old @map show@ + @Set.fromList@ +
-- @length@ traversals, refusing on the first duplicate key.
hasNoDupsOnShow :: Show a => [a] -> Bool
hasNoDupsOnShow = go Set.empty
  where
    go _ [] = True
    go seen (x : xs)
      | key `Set.member` seen = False
      | otherwise = let seen' = Set.insert key seen in seen' `seq` go seen' xs
      where key = show x

isReentrantCcs :: String -> Bool
isReentrantCcs "current" = True
isReentrantCcs "dont-care" = True
isReentrantCcs _ = False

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

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = case digits of
  "0" -> True
  (first : _) -> first >= '1' && first <= '9' && withinBounds (countDigits 0 digits)
  [] -> False
  where
    -- Single strict pass fusing the old bounded @length . take 11@ +
    -- @all@ + @length@ traversals: counts ASCII digits, saturating
    -- above 10, so longer or non-digit tails refuse in one pass.
    countDigits :: Int -> String -> Int
    countDigits n [] = n
    countDigits n (c : rest)
      | n > 10 = n
      | c < '0' || c > '9' = 11
      | otherwise = let n' = n + 1 in n' `seq` countDigits n' rest
    withinBounds :: Int -> Bool
    withinBounds n = n <= 10 && (n < 10 || digits <= "2147483647")
canonicalMethod _ = False

localBinder :: String -> AstBinder -> Either String AstIdent
localBinder rep binder = do
  valueIdentity False (binderIdent binder)
  unless (binderReps binder == [AstRep rep] && binderExported binder == Nothing)
    (Left ("local binder needs exactly [" ++ rep ++ "] and absent exported field"))
  Right (binderIdent binder)

intOp :: String -> AstIdent -> String -> AstExpr
intOp name ident number = AstOp (PrimOp name)
  [AstVar ident,AstLitArg (NumberLiteral "int" number)] [AstRep "int"] Nothing

-- The strict argument computation is source structure, not an inlining guess.
-- The original join and computed argument are matched by complete identities.
checkArm :: AstIdent -> AstIdent -> String -> AstExpr -> Either String AstIdent
checkArm formal join name (AstCase scrut binder (PrimAlt (AstRep "int"))
    [AstAlt DefaultAlt [] (AstApp target [AstVar actual])]) = do
  argument <- localBinder "int" binder
  unless (scrut == intOp name formal "1")
    (Left "arm must compute its original ordered x plus/minus canonical 1")
  unless (target == join && actual == argument)
    (Left "arm must tail-apply the exact original join to its computed binder")
  Right argument
checkArm _ _ _ _ = Left "arm must be one strict primitive-int DEFAULT case and unary join App"

checkBody :: AstIdent -> AstIdent -> AstExpr -> Either String ()
checkBody x y (AstLetNoEscape False [AstBind joinBinder rhs] body) = do
  join <- localBinder "lifted" joinBinder
  z <- case rhs of
    AstClosure "jumped-to" ccs [captured] [argument] expression (Just [AstRep "int"]) Nothing
      | isReentrantCcs ccs -> do
          ident <- localBinder "int" argument
          unless (captured == y) (Left "join must capture exactly the original second formal")
          unless (expression == AstOp (PrimOp "+#") [AstVar ident,AstVar y] [AstRep "int"] Nothing)
            (Left "join must add its original unary argument then captured y")
          Right ident
    _ -> Left "join must be jumped-to, nonprofiling, unary Int-result with exactly free=[y]"
  (condition,positive,negative) <- case body of
    AstCase scrut binder (PrimAlt (AstRep "int"))
      [AstAlt DefaultAlt [] no,AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes] -> do
        temporary <- localBinder "int" binder
        unless (scrut == intOp "<#" x "0") (Left "condition must be original x <# canonical 0")
        noArg <- checkArm x join "+#" no
        yesArg <- checkArm x join "-#" yes
        Right (temporary,noArg,yesArg)
    _ -> Left "join body needs primitive-int DEFAULT-first and canonical 1 alternatives"
  let locals = [x,y,join,z,condition,positive,negative]
  unless (hasNoDupsOnShow locals)
    (Left "original local full binder identities must all be distinct")
checkBody _ _ _ = Left "body must be one nonrecursive singleton let-no-escape"

-- Both arm edges explicitly initialize LONG6 then jump forward. The captured
-- original y stays in LONG4 until the shared join, with no intervening safe point.
joinCode :: [Op]
joinCode =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4
  ,OLLoad 2,OLdcLong 0,OLCmp,OIflt "negative"
  ,OLLoad 2,OLdcLong 1,OLAdd,OLStore 6,OGoto "join"
  ,OLabel "negative" [0,1,2,4],OLLoad 2,OLdcLong 1,OLSub,OLStore 6,OGoto "join"
  ,OLabel "join" [0,1,2,4,6],OLLoad 6,OLLoad 4,OLAdd,OLStore 8
  ,OALoad 1,OGetField,OLdcInt 0,OLLoad 8,OLAStore,OLdcInt 2,OIReturn]

projectIntJoinPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectIntJoinPlan wanted method docHash sourceHash doc = do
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
    AstClosure "reentrant" ccs [] [first,second] expression (Just [AstRep "int"]) Nothing
      | isReentrantCcs ccs -> do
          firstID <- localBinder "int" first
          secondID <- localBinder "int" second
          unless (firstID /= secondID) (Left "top formals must be distinct")
          Right (firstID,secondID,expression)
    _ -> Left "top must be closed nonprofiling reentrant binary Int-result without dead_end"
  checkBody x y body
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl n 2 TyLong | n <- [2,4,6,8]] joinCode admission
  validatePlan plan
  Right plan
