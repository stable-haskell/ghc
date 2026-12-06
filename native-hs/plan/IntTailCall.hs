-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | ADR 0029's single saturated own-module tail transfer. The caller supplies
-- the SAME fully validated, raw-byte-bound Ast and verified target-record
-- lookup. Supplied hashes assert provenance; this module does not hash inputs.
-- Final successful Codegen FUNCTION/entry-label/arity/class checks remain a
-- replay prerequisite. This lowers the caller, not the quotient callee.
module IntTailCall (projectIntTailCallPlan, isReentrantCcs) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
isReentrantCcs :: String -> Bool
isReentrantCcs "current" = True
isReentrantCcs "dont-care" = True
isReentrantCcs "caf" = True
isReentrantCcs "singleton" = True
isReentrantCcs _ = False

boundedNonempty :: String -> Bool
boundedNonempty [] = False
boundedNonempty text = within 1048576 text
  where
    within :: Int -> [a] -> Bool
    within _ [] = True
    within n (_ : rest) = n > 0 && within (n - 1) rest

valueIdent :: Bool -> AstIdent -> Either String ()
valueIdent top identity = do
  unless (identEntity identity == BindingEntity && identNamespace identity == "v"
      && identParent identity == Nothing && boundedNonempty (identName identity)
      && maybe True (\n -> n >= 0 && n <= 2147483647) (identOrdinal identity))
    (Left "invalid full value identity")
  if top
    then case (identUnit identity, identModule identity) of
      (Just unit, Just modul) | boundedNonempty unit && boundedNonempty modul -> Right ()
      _ -> Left "top identity must be fully qualified"
    else unless (identUnit identity == Nothing && identModule identity == Nothing
        && identOrdinal identity /= Nothing) (Left "local identity must be ordinal and unqualified")

localInt :: AstBinder -> Either String AstIdent
localInt binder = do
  valueIdent False (binderIdent binder)
  unless (binderReps binder == [AstRep "int"] && binderExported binder == Nothing)
    (Left "local binder must be exactly unexported-field-absent [int]")
  Right (binderIdent binder)

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old bounded @length . take 11@ +
-- @all@ + @length@ bank-label checks: counts ASCII digits,
-- saturating above 10, keeping the @"0"@, leading-zero and
-- @"2147483647"@ verdicts byte-identical.
bankLabel :: String -> Bool
bankLabel ('b' : digits) = case digits of
  "0" -> True
  (first : _) -> first >= '1' && first <= '9' && withinBounds (countDigits 0 digits)
  [] -> False
  where
    countDigits :: Int -> String -> Int
    countDigits n [] = n
    countDigits n (c : rest)
      | n > 10 = n
      | c < '0' || c > '9' = 11
      | otherwise = let n' = n + 1 in n' `seq` countDigits n' rest
    withinBounds :: Int -> Bool
    withinBounds n = n <= 10 && (n < 10 || digits <= "2147483647")
bankLabel _ = False

-- Bounded whole-top selection, including strings and all potential duplicate
-- matches. Never accept a prefix or erase an optional ordinal. Recursive top
-- groups are excluded: their Java path may continueOrYield instead of CONTINUE.
selectTop :: (AstIdent -> Bool) -> AstDoc -> Either String (AstBinder, AstRhs)
selectTop matches doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "selected top binding is absent") Right found
  where
    add found recursive binder rhs
      | not (matches (binderIdent binder)) = Right found
      | otherwise = case (found, recursive, rhs) of
          (Nothing, False, Just body) -> Right (Just (binder, body))
          (Nothing, True, _) -> Left "selected top binding is in a recursive group"
          (Nothing, _, Nothing) -> Left "selected top binding is a string"
          _ -> Left "selected top binding is not unique"
    items :: Int -> Maybe (AstBinder, AstRhs) -> [AstItem]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    items fuel found [] = Right (fuel, found)
    items fuel found (item : rest)
      | fuel <= 0 = Left "typed top selection bound exceeded"
      | otherwise = do
          (remaining, chosen) <- case item of
            AstString binder _ -> do
              selected <- add found False binder Nothing
              Right (fuel - 1, selected)
            AstBindGroup recursive binds -> do
              case (recursive, binds) of
                (_, []) -> Left "empty top binding group"
                (False, [_]) -> Right ()
                (False, _) -> Left "nonrecursive group cardinality is not one"
                _ -> Right ()
              bindings (fuel - 1) found recursive binds
          items remaining chosen rest
    bindings :: Int -> Maybe (AstBinder, AstRhs) -> Bool -> [AstBind]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    bindings fuel found _ [] = Right (fuel, found)
    bindings fuel found recursive (AstBind binder rhs : rest)
      | fuel <= 0 = Left "typed top selection bound exceeded"
      | otherwise = do
          chosen <- add found recursive binder (Just rhs)
          bindings (fuel - 1) chosen recursive rest

unaryFunction :: AstDoc -> (AstBinder, AstRhs) -> Either String (AstIdent, AstExpr)
unaryFunction doc (top, rhs) = do
  let identity = binderIdent top
  valueIdent True identity
  unless (identUnit identity == Just (astUnit doc) && identModule identity == Just (astModule doc)
      && binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top function must be own-module exported-present [lifted]")
  case rhs of
    AstClosure "reentrant" ccs [] [formal] body (Just [AstRep "int"]) Nothing
      | isReentrantCcs ccs -> do
          original <- localInt formal
          Right (original, body)
    _ -> Left "function must be closed reentrant unary [int] -> [int] without dead_end"

checkCaller :: AstIdent -> AstExpr -> Either String AstIdent
checkCaller formal (AstCase scrut binder (PrimAlt (AstRep "int"))
    [AstAlt DefaultAlt [] (AstApp callee [AstVar actual])]) = do
  temporary <- localInt binder
  unless (temporary /= formal && actual == temporary)
    (Left "case binder must be fresh and the exact sole tail argument")
  unless (scrut == AstOp (PrimOp "+#")
      [AstVar formal, AstLitArg (NumberLiteral "int" "2")] [AstRep "int"] Nothing)
    (Left "caller scrutinee must be original formal +# canonical 2#")
  valueIdent True callee
  Right callee
checkCaller _ _ = Left "caller must be one primitive-int DEFAULT case ending in one saturated unary App"

checkTarget :: MethodSpec -> AstIdent -> TargetBinding -> Either String ()
checkTarget method identity target = do
  unless (tbEntity target == "binding" && identEntity identity == BindingEntity
      && Just (tbUnit target) == identUnit identity
      && Just (tbModule target) == identModule identity
      && tbName target == identName identity && tbNs target == identNamespace identity
      && tbParent target == identParent identity && tbOrd target == identOrdinal identity)
    (Left "resolved target does not match every original App identity field")
  unless (tbParent target == Nothing && tbNs target == "v"
      && mOwner (tbMethod target) == msOwner method && bankLabel (mName (tbMethod target))
      && mName (tbMethod target) /= msName method
      && tbClassEntry target == msOwner method ++ ".class")
    (Left "resolved target owner, canonical bank label or recorded class mismatch")

-- | Strict original-source projection; no Auto import, target discovery,
-- name whitelist, callee inlining, allocation, frame or fallback lives here.
projectIntTailCallPlan :: WantedWorker -> MethodSpec -> String -> String
  -> (AstIdent -> Either String TargetBinding) -> AstDoc -> Either String Plan
projectIntTailCallPlan wanted method docHash sourceHash lookupTarget doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs wanted == "v" && astVersion doc == "2.2-draft"
      && boundedNonempty (astUnit doc) && boundedNonempty (astModule doc))
    (Left "wanted namespace or typed document header mismatch")
  unless (msBankX method == 0 && msBankY method == 1 && bankLabel (msName method))
    (Left "caller method needs canonical b<label> and fixed banks (0,1)")
  caller <- selectTop (\identity -> identUnit identity == Just (wwUnit wanted)
    && identModule identity == Just (wwModule wanted) && identName identity == wwName wanted
    && identNamespace identity == wwNs wanted) doc
  (formal, body) <- unaryFunction doc caller
  callee <- checkCaller formal body
  unless (callee /= binderIdent (fst caller)) (Left "self tail call is outside this seam")
  selected <- selectTop (== callee) doc
  (calleeFormal, calleeBody) <- unaryFunction doc selected
  unless (calleeBody == AstOp (PrimOp "quotInt#")
      [AstVar calleeFormal, AstLitArg (NumberLiteral "int" "3")] [AstRep "int"] Nothing)
    (Left "callee must be original quotInt# of its own formal and canonical 3#")
  target <- lookupTarget callee
  checkTarget method callee target
  let code = [OLabel "entry" [0,1],
        OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2,
        OLLoad 2, OLdcLong 2, OLAdd, OLStore 4,
        OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore,
        OALoad 1, OALoad 0, OGetOwnInfo target, OPutNext, OLdcInt 0, OIReturn]
      -- get_own_info is three emitted instructions, not one hidden macro.
      expanded = sum [case op of OGetOwnInfo _ -> 3; _ -> 1 :: Int | op <- code]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code
        (admission {aGate = planGateV15})
  unless (expanded <= limitMaxInstructions) (Left "expanded instruction cap exceeded")
  validatePlan plan
  Right plan
