-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Signed Int64# quotient/remainder using the existing native-plan-v1.13 ops.
--
-- This source projector admits only a top-level, closed, reentrant worker
-- with exactly two ordered [int64] formals and one direct quotInt64# or
-- remInt64# operation over a [int64] result. Each entry point admits exactly
-- one primop and one Int64# result; multi-result bodies refuse.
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
-- Signed-magnitude lowering reuses the v1.2 WORD vocabulary plus the bare ops
-- "ludiv"/"lurem": each pops LONG, LONG and pushes LONG via the exact
-- fixed Long.divideUnsigned / Long.remainderUnsigned (JJ)J calls. No
-- generic calls, no carrier/limit/new-ABI surface. Raw zero is undefined;
-- minBound/-1 remains unqualified and is excluded from the defined-result
-- oracle. Boxed exception guards stay in base. Fresh fixture capture
-- and native/JAR qualification remain UNRUN.
-- Pin: GHC 2c2ebfa8 primops.txt.pp:629-637 declares these two Int64#
-- operations (CanFail). Export.hs:442 spells Int64Rep as "int64"; Int# and
-- Int64# share a LONG bank physically but are distinct admitted source reps.
module Int64QuotRem (projectInt64QuotRemPlan, isReentrantCcs, assemblePlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
assemblePlan :: [[Op]] -> [Op]
assemblePlan = concat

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

projectInt64QuotRemPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectInt64QuotRemPlan wanted method docHash sourceHash doc = do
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
    AstClosure "reentrant" ccs [] [firstBinder, secondBinder] expression (Just [AstRep "int64"]) Nothing
      | isReentrantCcs ccs -> do
          unless (binderReps firstBinder == [AstRep "int64"] && binderExported firstBinder == Nothing)
            (Left "first formal representation/export differs")
          unless (binderReps secondBinder == [AstRep "int64"] && binderExported secondBinder == Nothing)
            (Left "second formal representation/export differs")
          valueIdentity False (binderIdent firstBinder)
          valueIdentity False (binderIdent secondBinder)
          unless (binderIdent firstBinder /= binderIdent secondBinder)
            (Left "formal identities must be distinct")
          Right (binderIdent firstBinder, binderIdent secondBinder, expression)
    _ -> Left "expected a closed nonprofiling reentrant binary Int64-to-Int64 closure without dead_end"
  (physical, dividendBank, divisorBank) <- case body of
    AstOp (PrimOp name) [AstVar dividend, AstVar divisor] [AstRep "int64"] Nothing -> do
      valueIdentity False dividend
      valueIdentity False divisor
      unless (dividend == first || dividend == second)
        (Left "dividend is not a complete formal identity")
      unless (divisor == first || divisor == second)
        (Left "divisor is not a complete formal identity")
      physical <- case name of
        "quotInt64#" -> Right OLUDiv
        "remInt64#" -> Right OLURem
        _ -> Left "body must be one direct signed quotInt64# or remInt64# of its formals"
      let bankOf ident = if ident == first then 0 else 1
      Right (physical, bankOf dividend, bankOf divisor)
    _ -> Left "body must be one direct signed quotInt64# or remInt64# of its formals"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      -- Sign masks are arithmetic-shifted bit patterns. Magnitude arithmetic
      -- wraps, so abs(minBound) is the unsigned magnitude 2^63, not a boxed
      -- Int overflow. Only quotient restores sx xor sy; remainder restores sx.
      signMasks = [OLLoad 2, OLdcInt 63, OLShr, OLStore 6,
                   OLLoad 4, OLdcInt 63, OLShr, OLStore 8]
      magnitudes = [OLLoad 2, OLLoad 6, OLXor, OLLoad 6, OLSub, OLStore 2,
                    OLLoad 4, OLLoad 8, OLXor, OLLoad 8, OLSub, OLStore 4]
      resultSign = if physical == OLUDiv
        then [OLLoad 6, OLLoad 8, OLXor, OLStore 6]
        else []
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank dividendBank 2
        , readBank divisorBank 4
        , signMasks
        , magnitudes
        , [OLLoad 2, OLLoad 4, physical, OLStore 10]
        , resultSign
        , [OLLoad 10, OLLoad 6, OLXor, OLLoad 6, OLSub, OLStore 10]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 10, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl slot 2 TyLong | slot <- [2, 4, 6, 8, 10]]
        code admission
  validatePlan plan
  Right plan
