-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Closed Float#/Double# square root under the Goal29 step5 v1.10 gate.
--
-- This source projector admits only a top-level, closed, reentrant worker
-- with one ordered [float] formal and one direct sqrtFloat# operation, or
-- one ordered [double] formal and one direct sqrtDouble# operation. The
-- float lane composes the existing OFF2d/ODSqrt/OD2f ops; the double lane
-- is the single ODSqrt op. There is no FSqrt macro op. It lowers through
-- the existing Fiber.w bank 0 and long locals; the Java stack is transient
-- and the existing (Fiber)I/RETURN2 ABI is unchanged. Source envelope
-- checks live here; plan hashes are provenance assertions only. Anything
-- outside the admitted shape refuses loudly.
--
-- The admitted shape matches the frozen fixtures
-- @native-hs/plan/fixtures/plan-fp-sqrt/{float,double}/Main.hs@: a closed
-- single-formal worker whose body is the direct primop applied to its
-- exact formal identity, with the same-lane result representation.
-- IEEE-754 square root is correctly rounded once with
-- round-to-nearest-even on the exact value; NaN inputs stay NaN and are
-- observed only by class, never by bits, per the fixture convention.
module FpSqrt (projectFpSqrtPlan, projectFloatSqrtPlan, projectDoubleSqrtPlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV110)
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

-- Scan the complete bounded top list, including strings, before selecting.
-- Do not accept a prefix, erase an ordinal, or hide an ambiguous short key.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    -- One wanted-worker key instead of four per-binder projections and
    -- per-binder 'Just' allocations (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
    wantKey = (Just (wwUnit wanted), Just (wwModule wanted), wwName wanted, wwNs wanted)
    matches binder = let ident = binderIdent binder in
      (identUnit ident, identModule ident, identName ident, identNamespace ident) == wantKey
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

-- | Canonical @b<label>@ spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@/@take@/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = check digits
  where
    check :: String -> Bool
    check [] = False
    check (first : rest)
      | first < '0' || first > '9' = False
      | otherwise = go 1 first rest
    go :: Int -> Char -> String -> Bool
    go count firstChar [] =
      count <= 10 && (count == 1 || firstChar /= '0')
      && (count < 10 || digits <= "2147483647")
    go count firstChar (c : cs)
      | c < '0' || c > '9' = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) firstChar cs
canonicalMethod _ = False

-- | Shared square-root projector: the float-lane bit rides the admitted
-- formal rep instead of rescanning the emitted code in the lane entries
-- below (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
projectFpSqrtPlanInner
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String (Plan, Bool)
projectFpSqrtPlanInner wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV110 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/"
      ++ map (\c -> if c == '.' then '/' else c) (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (formalRep, closureRep, formal, body) <- case rhs of
    AstClosure "reentrant" ccs [] [AstBinder formal [AstRep formalRep] Nothing] expression (Just [AstRep resultRep]) Nothing
      | (ccs == "current" || ccs == "dont-care") && (resultRep == "float" || resultRep == "double") -> do
          valueIdentity False formal
          Right (formalRep, resultRep, formal, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary FP closure without dead_end"
  case body of
    AstOp (PrimOp name) [AstVar ident] [AstRep result] Nothing -> do
      valueIdentity False ident
      unless (ident == formal) (Left "sqrt operand is not its exact formal identity")
      unless (closureRep == result) (Left "sqrt closure result differs from body result")
      case (formalRep, name, result) of
        ("float", "sqrtFloat#", "float") -> Right ()
        ("double", "sqrtDouble#", "double") -> Right ()
        _ -> Left "sqrt operation/formal/result differs"
    _ -> Left "body must be the original direct unary sqrt of its formal"
  let arithmetic = if formalRep == "float"
        then [OLLoad 2, OL2I, OIntBitsToFloat, OFF2d, ODSqrt, OD2f, OFloatToRawIntBits, OI2L
          , OLdcLong 4294967295, OLAnd, OLStore 4]
        else [OLLoad 2, OLongBitsToDouble, ODSqrt, ODoubleToRawLongBits, OLStore 4]
      -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
        [ [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        , arithmetic
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right (plan, formalRep == "float")

-- | Float-only lane entry over the shared projector: admits exactly the
-- OFF2d-composed plans, so the float sqrt lane never competes for
-- double docs.
-- | One original unary Float#/Double# square root, fixed word-bank transport.
-- MethodSpec keeps the established shared route signature; X0/Y1 is checked
-- even though no second argument bank is read.
projectFpSqrtPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectFpSqrtPlan wanted method docHash sourceHash doc = do
  (plan, _) <- projectFpSqrtPlanInner wanted method docHash sourceHash doc
  Right plan

projectFloatSqrtPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectFloatSqrtPlan wanted method docHash sourceHash doc = do
  (plan, isFloat) <- projectFpSqrtPlanInner wanted method docHash sourceHash doc
  unless isFloat (Left "not a float sqrt composition")
  Right plan

-- | Double-only lane entry over the shared projector: admits exactly the
-- pure-ODSqrt plans, so the double sqrt lane never competes for float docs.
projectDoubleSqrtPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectDoubleSqrtPlan wanted method docHash sourceHash doc = do
  (plan, isFloat) <- projectFpSqrtPlanInner wanted method docHash sourceHash doc
  unless (not isFloat) (Left "not a double pure sqrt")
  Right plan
