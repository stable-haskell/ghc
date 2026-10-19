-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Narrow v1.6 lowering for Float#/Double# less-than or equality primops
-- whose Int# result selects two literal-return arms. This is not a floating
-- literal-pattern lowering. fcmpg/dcmpg makes unordered NaN positive, so
-- iflt and ifeq both leave NaNs in DEFAULT; signed zeros compare equal.
-- Hashes are producer assertions; callers still require validated source,
-- exact worker selection and compiler-recorded method/bank bindings.
module FpCompareCase (projectFpCompareCasePlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV14)
import PlanModel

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

-- Scan the whole bounded top-level list. A short name or first-match
-- selection cannot hide duplicate full identities.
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

localBinder :: [AstRep] -> AstBinder -> Either String AstIdent
localBinder reps binder = do
  valueIdentity False (binderIdent binder)
  unless (binderReps binder == reps && binderExported binder == Nothing)
    (Left "local binder representation/export differs")
  Right (binderIdent binder)

intLiteral :: AstLiteral -> Either String Integer
intLiteral (NumberLiteral "int" text) = checkCanonicalInt64 text
intLiteral _ = Left "literal must be canonical Int#"

literalReturn :: AstExpr -> Either String Integer
literalReturn (AstLit literal) = intLiteral literal
literalReturn _ = Left "case arm must return one Int# literal"

-- Exact source shape: a direct two-formal FP comparison primop is the
-- scrutinee, with DEFAULT and 1# alternatives and distinct Int# returns.
checkCase :: FpLane -> FpPredicate -> AstIdent -> AstIdent -> AstExpr
  -> Either String (Integer, Integer)
checkCase lane predicate left right
    (AstCase (AstOp (PrimOp operation) [AstVar x, AstVar y] [AstRep "int"] Nothing)
      caseBinder (PrimAlt (AstRep "int")) alternatives) = do
  let expectedOp = case (lane, predicate) of
        (FpFloat, FpLess) -> "ltFloat#"
        (FpDouble, FpLess) -> "<##"
        (FpFloat, FpEqual) -> "eqFloat#"
        (FpDouble, FpEqual) -> "==##"
  unless (operation == expectedOp) (Left "case comparison operator differs from FP lane")
  unless (x == left && y == right) (Left "comparison operands differ in full ordered identities")
  valueIdentity False x
  valueIdentity False y
  binder <- localBinder [AstRep "int"] caseBinder
  unless (binder /= left && binder /= right) (Left "case binder collides with a formal")
  case alternatives of
    [AstAlt DefaultAlt [] defaultExpr, AstAlt (LitAlt (NumberLiteral "int" "1")) [] trueExpr] -> do
      defaultValue <- literalReturn defaultExpr
      trueValue <- literalReturn trueExpr
      unless (defaultValue /= trueValue) (Left "case arms must return distinct Int# literals")
      Right (defaultValue, trueValue)
    _ -> Left "case requires DEFAULT and exactly the 1# Int# alternative, without binders"
checkCase _ _ _ _ _ = Left "body must be a direct supported FP comparison case over both formals"

data FpLane = FpFloat | FpDouble deriving (Eq, Show)
data FpPredicate = FpLess | FpEqual deriving (Eq, Show)

workerShape :: WantedWorker -> Either String (FpLane, FpPredicate)
workerShape wanted = case wwName wanted of
  "rawFloatLtCase" -> Right (FpFloat, FpLess)
  "rawDoubleLtCase" -> Right (FpDouble, FpLess)
  "rawFloatEqCase" -> Right (FpFloat, FpEqual)
  "rawDoubleEqCase" -> Right (FpDouble, FpEqual)
  _ -> Left "wanted worker is outside the exact FP compare-case family"

projectFpCompareCasePlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectFpCompareCasePlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  baseAdmission <- emitAdmissionV14 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/"
      ++ map (\c -> if c == '.' then '/' else c) (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (expectedLane, predicate) <- workerShape wanted
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (lane, left, right, caseBody) <- case rhs of
    AstClosure "reentrant" ccs [] [argX, argY] body (Just [AstRep "int"]) Nothing
      | ccs `elem` ["current", "dont-care"] -> do
          leftRep <- laneRep (binderReps argX)
          rightRep <- laneRep (binderReps argY)
          unless (leftRep == rightRep) (Left "FP formals must have the same lane")
          leftID <- localBinder [AstRep leftRep] argX
          rightID <- localBinder [AstRep rightRep] argY
          unless (leftID /= rightID) (Left "FP formal identities must be distinct")
          let lane = if leftRep == "float" then FpFloat else FpDouble
          unless (lane == expectedLane) (Left "worker name and FP formal lane differ")
          Right (lane, leftID, rightID, body)
    _ -> Left "expected closed nonprofiling reentrant two-FP-formal Int# closure without dead_end"
  (defaultValue, trueValue) <- checkCase lane predicate left right caseBody
  let cmp = case lane of FpFloat -> OFCmpG; FpDouble -> ODCmpG
      branch = case predicate of
        FpLess -> OIflt "case_true"
        FpEqual -> OIfeq "case_true"
      loadFP slot = case lane of
        FpFloat -> [OLLoad slot, OL2I, OIntBitsToFloat]
        FpDouble -> [OLLoad slot, OLongBitsToDouble]
      bankRead index slot = [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore slot]
      code = [OLabel "entry" [0,1]]
        ++ bankRead 0 2 ++ bankRead 1 4
        ++ loadFP 2 ++ loadFP 4 ++ [cmp, branch]
        ++ [OLdcLong defaultValue, OLStore 6, OGoto "case_join"
           ,OLabel "case_true" [0,1,2,4], OLdcLong trueValue, OLStore 6
           ,OLabel "case_join" [0,1,2,4,6]
           ,OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code (baseAdmission {aGate = planGateV16})
  validatePlan plan
  Right plan
  where
    laneRep [AstRep "float"] = Right "float"
    laneRep [AstRep "double"] = Right "double"
    laneRep _ = Left "FP formal must have exactly [float] or [double] reps"
