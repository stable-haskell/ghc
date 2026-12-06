-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Original unary Int# literal dispatch, using only existing native-plan-v1.
-- The caller supplies the SAME bounded canonical, fully validated AST and
-- compiler-recorded source/document/method binding. Hashes are assertions,
-- not schema or source proof. No Java-stack state, calls or safe points.
-- DEFAULT-first is the frozen JSTG-V2 V6.4 source contract, not a guessed
-- producer shape. Fresh pinned capture and native/JAR qualification are owed.
module IntPrimitiveCase (projectIntPrimitiveCasePlan, isReentrantCcs) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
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

localBinder :: AstBinder -> Either String AstIdent
localBinder binder = do
  valueIdentity False (binderIdent binder)
  unless (binderReps binder == [AstRep "int"] && binderExported binder == Nothing)
    (Left "local binder needs exactly [int] reps and no exported field")
  Right (binderIdent binder)

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old @not . null@ + bounded-length +
-- @all@ literal-text gate: 1 to 20 ASCII digits with at most one
-- leading sign, refusing early past 20 characters.
int64LiteralBounds :: String -> Bool
int64LiteralBounds = go (0 :: Int)
  where
    go n [] = n >= 1 && n <= 20
    go n (c : rest)
      | n >= 20 = False
      | c == '-' || (c >= '0' && c <= '9') =
          let n' = n + 1 in n' `seq` go n' rest
      | otherwise = False

-- Bound BEFORE numeric parsing; reject Unicode digits, -0, leading zeroes,
-- host-sized overflow, and every other literal kind.
intLiteral :: AstLiteral -> Either String Integer
intLiteral (NumberLiteral "int" text) = do
  unless (int64LiteralBounds text)
    (Left "literal exceeds canonical signed-64 text bounds")
  checkCanonicalInt64 text
intLiteral _ = Left "literal must be canonical int"

literalReturn :: AstExpr -> Either String Integer
literalReturn (AstLit literal) = intLiteral literal
literalReturn _ = Left "arm must return one original int literal"

checkCase :: AstIdent -> AstExpr -> Either String (Integer,Integer,Integer,Integer,Integer)
checkCase formal (AstCase (AstApp ident []) binder (PrimAlt (AstRep "int")) alternatives) = do
  valueIdentity False ident
  unless (ident == formal) (Left "scrutinee differs from complete original formal")
  fresh <- localBinder binder
  unless (fresh /= formal) (Left "case binder collides with formal identity")
  case alternatives of
    [AstAlt DefaultAlt [] no,AstAlt (LitAlt first) [] yesA,AstAlt (LitAlt second) [] yesB] -> do
      tagA <- intLiteral first
      tagB <- intLiteral second
      unless (tagA /= tagB) (Left "literal tags must be distinct")
      noValue <- literalReturn no
      aValue <- literalReturn yesA
      bValue <- literalReturn yesB
      Right (tagA,tagB,noValue,aValue,bValue)
    _ -> Left "case must have exactly DEFAULT first and two literal arms, without binders"
checkCase _ _ = Left "body must be direct primitive int case of original unary formal"

-- Canonical 32 operations, four forward labels, peak four physical stack
-- words. Each arm initializes slot4; the first taken arm jumps past caseB.
caseCode :: (Integer,Integer,Integer,Integer,Integer) -> [Op]
caseCode (tagA,tagB,noValue,aValue,bValue) =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OLLoad 2,OLdcLong tagA,OLCmp,OIfeq "caseA"
  ,OLLoad 2,OLdcLong tagB,OLCmp,OIfeq "caseB"
  ,OLdcLong noValue,OLStore 4,OGoto "return"
  ,OLabel "caseA" [0,1,2],OLdcLong aValue,OLStore 4,OGoto "return"
  ,OLabel "caseB" [0,1,2],OLdcLong bValue,OLStore 4
  ,OLabel "return" [0,1,2,4],OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]

projectIntPrimitiveCasePlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectIntPrimitiveCasePlan wanted method docHash sourceHash doc = do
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
  (formal,body) <- case rhs of
    AstClosure "reentrant" ccs [] [argument] expression (Just [AstRep "int"]) Nothing
      | isReentrantCcs ccs -> do
          ident <- localBinder argument
          Right (ident,expression)
    _ -> Left "expected closed nonprofiling reentrant unary Int-result closure without dead_end"
  checked <- checkCase formal body
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong] (caseCode checked) admission
  validatePlan plan
  Right plan
