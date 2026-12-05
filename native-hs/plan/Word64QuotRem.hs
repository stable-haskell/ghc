-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Unsigned Word64# quotient and remainder, native-plan-v1.13.
--
-- This source projector admits only a top-level, closed, reentrant worker
-- with exactly two ordered [word64] formals and one direct quotWord64# or
-- remWord64# operation over a [word64] result. Each entry point admits exactly
-- one primop and one Word64# result; multi-result bodies refuse.
-- Either complete formal may appear in either operand position, including
-- reversed or repeated formals: the actual AST operand order is preserved
-- through emission because division is noncommutative. Literals, cases,
-- calls, captures, and boxed casts refuse.
--
-- Caller prerequisites: bounded original pinned-jvm64 document with
-- completed canonical/schema/header/semantic validation, established raw
-- source/document hashes and compiler-recorded MethodSpec. Hashes here are
-- assertions, not independent freshness/semantic proof. Parent routing
-- enforces binary banks X0/Y1: the first formal arrives in w[0], the
-- second in w[1], and the single result returns in w[0].
--
-- Physical emission is the v1.2 WORD vocabulary plus ONLY the bare ops
-- "ludiv"/"lurem": each pops LONG, LONG and pushes LONG via the exact
-- fixed Long.divideUnsigned / Long.remainderUnsigned (JJ)J calls. No
-- generic calls, no carrier/limit/new-ABI surface. Raw zero is undefined
-- and excluded from the defined-result oracle. Fresh fixture capture
-- and native/JAR qualification remain UNRUN.
-- Pin: GHC 2c2ebfa8 primops.txt.pp:673-681 declares these CanFail ops.
-- Export.hs:447 spells Word64Rep as "word64"; Word# remains distinct.
module Word64QuotRem (projectWord64QuotRemPlan, assemble) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 linearizes the Ast-typed Word#/Word64# kernel projectors with
-- single-pass builders: emission fragments combine with 'assemble' (each
-- element consed once, left-to-right) instead of per-node @(++)@,
-- multi-stage lowering folds in one pass, and closed control tags match
-- with direct equality instead of @`elem`@ filters.
-- Outputs and refusal verdicts are byte-identical.
-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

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
-- Preserve complete identities and reject ambiguity instead of a prefix.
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

projectWord64QuotRemPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWord64QuotRemPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admissionV12 <- emitAdmissionV12 worker docHash sourceHash
  let admission = admissionV12 {aGate = planGateV113}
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
  (first, second, body) <- case rhs of
    AstClosure "reentrant" ccs [] [firstBinder, secondBinder] expression (Just [AstRep "word64"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          unless (binderReps firstBinder == [AstRep "word64"] && binderExported firstBinder == Nothing)
            (Left "first formal representation/export differs")
          unless (binderReps secondBinder == [AstRep "word64"] && binderExported secondBinder == Nothing)
            (Left "second formal representation/export differs")
          valueIdentity False (binderIdent firstBinder)
          valueIdentity False (binderIdent secondBinder)
          unless (binderIdent firstBinder /= binderIdent secondBinder)
            (Left "formal identities must be distinct")
          Right (binderIdent firstBinder, binderIdent secondBinder, expression)
    _ -> Left "expected a closed nonprofiling reentrant binary Word64-to-Word64 closure without dead_end"
  (physical, dividendBank, divisorBank) <- case body of
    AstOp (PrimOp name) [AstVar dividend, AstVar divisor] [AstRep "word64"] Nothing -> do
      valueIdentity False dividend
      valueIdentity False divisor
      unless (dividend == first || dividend == second)
        (Left "dividend is not a complete formal identity")
      unless (divisor == first || divisor == second)
        (Left "divisor is not a complete formal identity")
      physical <- case name of
        "quotWord64#" -> Right OLUDiv
        "remWord64#" -> Right OLURem
        _ -> Left "body must be one direct unsigned quotWord64# or remWord64# of its formals"
      let bankOf ident = if ident == first then 0 else 1
      Right (physical, bankOf dividend, bankOf divisor)
    _ -> Left "body must be one direct unsigned quotWord64# or remWord64# of its formals"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank dividendBank 2
        , readBank divisorBank 4
        , [OLLoad 2, OLLoad 4, physical, OLStore 6]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
