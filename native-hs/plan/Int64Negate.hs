-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission and whole-method lowering of direct unary negateInt64#.
--
-- Caller prerequisites: the pinned JSTG document has passed canonical JSON,
-- schema/header/semantic validation and input resource bounds. Hashes bind
-- the actual document/source bytes; they are caller assertions, not proofs.
-- MethodSpec supplies the compiler-resolved owner/entry label, which the
-- unchanged Java bridge checks against the actual admitted binding.
--
-- Admit exactly one qualified top-level closed, reentrant Int64# -> Int64#
-- closure whose ORIGINAL direct op is negateInt64# with one operand: either
-- the exact sole formal or one canonical Int64# number literal. No dummy
-- second argument, case, call or capture is admitted. The sole argument and
-- result use w[0]. Haskell emits every physical op: slot 2 holds the
-- argument, slot 4 the wrapped 0-x result, then RETURN (=2). Pinned
-- primops.txt.pp row 617 (Int64NegOp) types negateInt64# as
-- Int64# -> Int64#; minBound negation wraps to minBound. No new IR op,
-- runtime call, reference-bank mutation or safepoint is needed.
--
-- SHAPE BET: the retained 207 boot docs contain no such direct raw unary
-- worker. Fresh capture of fixtures/negate/Main.hs must confirm this shape;
-- otherwise it is unsupported. Synthetic checks do not discharge that bet.
module Int64Negate (projectInt64NegatePlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import qualified LowerAddLiteral as Literal (checkLitInt64)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import T1Encoder (selectTopWorker)

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
hasNoDupsOn :: Ord a => [a] -> Bool
hasNoDupsOn = go Set.empty
  where
    go _ [] = True
    go seen (x : xs)
      | x `Set.member` seen = False
      | otherwise = let seen' = Set.insert x seen in seen' `seq` go seen' xs

namesMatchSet :: [String] -> [String] -> Bool
namesMatchSet want have =
  length want == length have && all (`Set.member` wantSet) have
  where
    wantSet = Set.fromList want

identityFieldSet :: Set.Set String
identityFieldSet = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

assemblePlan :: [[Op]] -> [Op]
assemblePlan = concat

type Fields = [(String, JVal)]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | hasNoDupsOn (map fst fields) = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

field :: String -> Fields -> Either String JVal
field name fields = maybe (Left ("missing field: " ++ name)) Right (lookup name fields)

text :: String -> Fields -> Either String String
text name fields = do
  value <- field name fields
  case value of
    JStr string -> Right string
    _ -> Left (name ++ ": expected string")

items :: String -> Fields -> Either String [JVal]
items name fields = do
  value <- field name fields
  case value of
    JArr values -> Right values
    _ -> Left (name ++ ": expected array")

int64Rep :: String -> Fields -> Either String ()
int64Rep name fields = do
  reps <- items name fields
  unless (reps == [JStr "int64"]) (Left (name ++ ": expected exactly [int64]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
canonicalOrd :: String -> Bool
canonicalOrd "0" = True
canonicalOrd digits@(first : _) =
  first >= '1' && first <= '9' && withinBounds (countDigits 0 digits)
  where
    -- Single strict pass fusing the old @length@ + @all@ + @length@
    -- traversals: counts ASCII digits, saturating above 10, so any
    -- longer or non-digit tail refuses without further passes.
    countDigits :: Int -> String -> Int
    countDigits n [] = n
    countDigits n (c : rest)
      | n > 10 = n
      | not (asciiDigit c) = 11
      | otherwise = let n' = n + 1 in n' `seq` countDigits n' rest
    withinBounds :: Int -> Bool
    withinBounds n = n <= 10 && (n < 10 || digits <= "2147483647")
canonicalOrd [] = False

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old @length digits <= 20@ + @all@
-- sign/digit probe: counts valid characters, refusing early past 20
-- characters or on the first invalid character. Verdicts match the
-- old pair on every input, including empty and adversarial long texts.
int64TextBounds :: String -> Bool
int64TextBounds = go (0 :: Int)
  where
    go n [] = n <= 20
    go n (c : rest)
      | n >= 20 = False
      | c == '-' || asciiDigit c = let n' = n + 1 in n' `seq` go n' rest
      | otherwise = False

-- Close the shallow Gate reader before comparing all six identity fields.
-- This lane is ns=v, for which the schema excludes a parent field.
valueIdent :: String -> JVal -> Either String Ident
valueIdent site value = do
  fields <- object site value
  let fieldMap = Map.fromList fields
  unless (all (`Set.member` identityFieldSet)
      (map fst fields)) (Left (site ++ ": unsupported identity field"))
  entity <- text "entity" fields
  name <- text "name" fields
  namespace <- text "ns" fields
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case Map.lookup "ord" fieldMap of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (Map.lookup "unit" fieldMap, Map.lookup "module" fieldMap) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  int64Rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- The single operand is a leaf: either the exact formal identity or one
-- canonical Int64# number literal. Int64# literals carry the int64 number
-- tag; an int-typed literal refuses (no rep relabeling). The
-- canonical-text/range rules are rep-independent, so after the int64 tag
-- gate the frozen shared int64 parser decides acceptance over a
-- tag-substituted copy; the admitted shape keeps type int64.
operand :: Ident -> JVal -> Either String [Op]
operand argument value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      unless (ident == argument) (Left "operand.var is not the exact formal identity")
      Right [OLLoad 2]
    [("lit", literal)] -> do
      literalFields <- object "operand.lit" literal
      unless (namesMatchSet ["l", "type", "value"] (map fst literalFields))
        (Left "operand.lit: unsupported or missing keys")
      tag <- text "l" literalFields
      rep <- text "type" literalFields
      unless (tag == "number" && rep == "int64")
        (Left "operand.lit is not an int64 number literal")
      digits <- text "value" literalFields
      -- Bound parsing before the shared canonical-int64 gate. A signed
      -- int64 takes at most 20 characters; all decimal digits are ASCII.
      unless (int64TextBounds digits)
        (Left "operand.lit.value exceeds canonical int64 text bounds")
      number <- Literal.checkLitInt64
        (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])])
      Right [OLdcLong number]
    _ -> Left "operand must contain exactly one var or lit"

-- | Pure source admission plus physical emission. The production argument
-- is w[0], with the result in w[0]; MethodSpec cannot remap this bank.
projectInt64NegatePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectInt64NegatePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0)
    (Left "single-Int64# argument bank must be exactly 0")
  case msName method of
    'b' : digits | not (null digits) && all asciiDigit digits -> Right ()
    _ -> Left "method name is not b<label>"
  _ <- object "document" doc
  entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
  entryFields <- object "binding" entry
  binder <- field "binder" entryFields >>= object "binding.binder"
  binderIdent <- field "id" binder >>= valueIdent "binding.binder.id"
  unless (identUnit binderIdent == Just (wwUnit want)
      && identModule binderIdent == Just (wwModule want)
      && identName binderIdent == Just (wwName want)
      && identNs binderIdent == Just (wwNs want)) (Left "binding full qualified identity differs")
  binderReps <- items "reps" binder
  unless (binderReps == [JStr "lifted"]) (Left "top-level closure binder reps must be [lifted]")
  rhsValue <- field "rhs" entryFields
  rhs <- object "rhs" rhsValue
  kind <- text "kind" rhs
  unless (kind == "closure") (Left "rhs.kind is not closure")
  checkUpdateReentrant rhsValue
  free <- items "free" rhs
  unless (null free) (Left "worker has free variables")
  int64Rep "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal only
    _ -> Left "worker arity is not exactly one Int64# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == "negateInt64#")
    (Left ("operation is not direct negateInt64#: " ++ opKind ++ " " ++ opName))
  int64Rep "result_reps" body
  values <- items "args" body
  load <- case values of
    [only] -> operand argument only
    _ -> Left "negateInt64# arity is not one"
  let code = assemblePlan
        [ [ OLabel "entry" [0, 1] , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2 , OLdcLong 0 ]
        , load
        , [ OLSub, OLStore 4 ]
        , [ OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
