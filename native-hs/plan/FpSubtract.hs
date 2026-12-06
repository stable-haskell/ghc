-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate Goal0029 subtraction source family under the existing v1.4
-- physical grammar. The original ADR0028 Add projectors stay Add-only.
--
-- Caller prerequisites: the SAME bounded fully validated typed document,
-- jvm64 profile, original source/document hashes and recorded method/banks.
-- Hashes assert provenance, not source correctness. Source capture and
-- independent native/JAR qualification of the original fixtures remain owed.
-- Non-NaN results compare by exact bits; NaNs only by arithmetic class.
-- No raw NaN sign/payload/signaling composition or FP-status claim is made.
module FpSubtract (projectFpSubtractPlan) where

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

-- | Exactly one original binary subtraction of distinct ordered formals.
-- Flip and store the right LONG before either FP conversion. Conversion
-- order remains left then right, preserving the constrained Float templates.
projectFpSubtractPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectFpSubtractPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV14 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (rep, leftFormal, rightFormal, body) <- case rhs of
    AstClosure "reentrant" ccs [] [left, right] expression (Just [AstRep rep]) Nothing
      | (ccs == "current" || ccs == "dont-care") && (rep == "float" || rep == "double") -> do
          mapM_ (valueIdentity False . binderIdent) [left, right]
          unless (all (\b -> binderReps b == [AstRep rep] && binderExported b == Nothing) [left, right])
            (Left "formal representation/export differs")
          unless (binderIdent left /= binderIdent right) (Left "duplicate complete formal identity")
          Right (rep, binderIdent left, binderIdent right, expression)
    _ -> Left "expected a closed nonprofiling reentrant binary FP closure without dead_end"
  let original = if rep == "float" then "minusFloat#" else "-##"
  case body of
    AstOp (PrimOp name) [AstVar left, AstVar right] [AstRep result] Nothing -> do
      mapM_ (valueIdentity False) [left, right]
      unless (name == original && left == leftFormal && right == rightFormal && result == rep)
        (Left "subtraction operation/ordered formals/result differs")
    _ -> Left "body must be original direct subtraction of its two ordered formals"
  let readBank index slot = [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore slot]
      sign = if rep == "float" then 2147483648 else -9223372036854775808
      flipRight = [OLLoad 4, OLdcLong sign, OLXor, OLStore 4]
      arithmetic = if rep == "float"
        then [OLLoad 2, OL2I, OIntBitsToFloat, OLLoad 4, OL2I, OIntBitsToFloat,
              OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6]
        else [OLLoad 2, OLongBitsToDouble, OLLoad 4, OLongBitsToDouble,
              ODAdd, ODoubleToRawLongBits, OLStore 6]
      -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , flipRight
        , arithmetic
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong] code admission
  validatePlan plan
  Right plan
