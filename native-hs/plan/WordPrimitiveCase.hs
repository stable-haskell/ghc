-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Original unary Word# literal dispatch, using only existing native-plan-v1.
-- The caller supplies the SAME bounded canonical, fully validated AST and
-- compiler-recorded source/document/method binding. Hashes are assertions,
-- not schema or source proof. No Java-stack state, calls or safe points.
-- Equality alone uses LONG zero/nonzero; no signed ordering or bias.
-- DEFAULT-first is the frozen JSTG-V2 V6.4 source contract, not a guessed
-- producer shape. Fresh pinned capture and native/JAR qualification are owed.
module WordPrimitiveCase (projectWordPrimitiveCasePlan, decimalValue) where

import Control.Monad (unless)
import Data.Char (ord)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 linearizes the Ast-typed Word#/Word64# kernel projector: the
-- closed control tag matches with direct equality instead of an @`elem`@
-- filter. Emission is already a single literal fragment.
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

localBinder :: AstBinder -> Either String AstIdent
localBinder binder = do
  valueIdentity False (binderIdent binder)
  unless (binderReps binder == [AstRep "word"] && binderExported binder == Nothing)
    (Left "local binder needs exactly [word] reps and no exported field")
  Right (binderIdent binder)

-- Bound before parsing unsigned decimal; reject signs, leading zeroes,
-- Unicode digits and values above maxWord BEFORE the signed-LONG bijection.
-- Mapping BOTH tags and returns preserves every bit, including bit63.
wordLiteral :: AstLiteral -> Either String Integer
wordLiteral (NumberLiteral "word" digits) = do
  unless (length (take 21 digits) <= 20 && canonical digits)
    (Left "literal must be bounded canonical unsigned ASCII word")
  let number = decimalValue digits
  unless (number <= 18446744073709551615) (Left "word literal exceeds unsigned64")
  Right (if number < 9223372036854775808 then number else number - 18446744073709551616)
  where
    canonical "0" = True
    canonical (first:rest) = first >= '1' && first <= '9'
      && all (\c -> c >= '0' && c <= '9') rest
    canonical [] = False
wordLiteral _ = Left "literal must have original word type"

-- | Total strict decimal accumulator over canonical ASCII digits.
-- Replaces the former bare strict left-fold site with explicit
-- strict recursion; values are byte-identical on every input.
decimalValue :: String -> Integer
decimalValue = go 0
  where
    go :: Integer -> String -> Integer
    go acc [] = acc
    go acc (c : rest) =
      let acc' = acc * 10 + toInteger (ord c - ord '0')
      in acc' `seq` go acc' rest

literalReturn :: AstExpr -> Either String Integer
literalReturn (AstLit literal) = wordLiteral literal
literalReturn _ = Left "arm must return one original word literal"

checkCase :: AstIdent -> AstExpr -> Either String (Integer,Integer,Integer,Integer,Integer)
checkCase formal (AstCase (AstApp ident []) binder (PrimAlt (AstRep "word")) alternatives) = do
  valueIdentity False ident
  unless (ident == formal) (Left "scrutinee differs from complete original formal")
  fresh <- localBinder binder
  unless (fresh /= formal) (Left "case binder collides with formal identity")
  case alternatives of
    [AstAlt DefaultAlt [] no,AstAlt (LitAlt first) [] yesA,AstAlt (LitAlt second) [] yesB] -> do
      tagA <- wordLiteral first
      tagB <- wordLiteral second
      unless (tagA /= tagB) (Left "literal tags must be distinct")
      noValue <- literalReturn no
      aValue <- literalReturn yesA
      bValue <- literalReturn yesB
      Right (tagA,tagB,noValue,aValue,bValue)
    _ -> Left "case must have exactly DEFAULT first and two literal arms, without binders"
checkCase _ _ = Left "body must be direct primitive word case of original unary formal"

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

projectWordPrimitiveCasePlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordPrimitiveCasePlan wanted method docHash sourceHash doc = do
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
    AstClosure "reentrant" ccs [] [argument] expression (Just [AstRep "word"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          ident <- localBinder argument
          Right (ident,expression)
    _ -> Left "expected closed nonprofiling reentrant unary Word-result closure without dead_end"
  checked <- checkCase formal body
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong] (caseCode checked) admission
  validatePlan plan
  Right plan
