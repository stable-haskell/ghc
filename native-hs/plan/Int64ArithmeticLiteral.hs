-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary Int64# arithmetic with exactly one signed literal.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation, bounded original inputs, established raw source/document hashes
-- and the exact compiler-recorded MethodRef. Parent routing enforces bank0.
-- Exact closed/reentrant qualified top[lifted], ONE ordinal local [int64]
-- formal, [int64] closure/op result, direct ORIGINAL
-- plusInt64#/subInt64#/timesInt64# with exactly one sole full-formal var and
-- one number/int64 literal, either operand position. Source order is
-- preserved, including literal-minus-variable. Canonical signed ASCII decimal
-- -2^63..2^63-1 becomes OLdcLong; existing LONG arithmetic wraps modulo2^64.
-- Both-var, both-literal, two-formal wrappers, captures, calls/cases/other
-- reps refuse. The old T1 and binary lanes are unchanged.
--
-- Operator pin: pinned primops.txt.pp rows 619/623/625 declare
-- plusInt64#/subInt64#/timesInt64# (Int64# -> Int64# -> Int64#). Int64 and Int
-- stay distinct source reps: an [int] formal or [int] result refuses, and an
-- [int]-typed literal refuses; only the [int64] number literal is admitted.
-- The canonical-text/range rules are rep-independent, so after the int64 tag
-- gate the frozen shared int64 parser decides acceptance over a
-- tag-substituted copy; the admitted shape keeps type int64.
--
-- Existing v1 operations only: unary slots2/result4, w[0] writeback/RETURN2.
-- No Java allocator, new carrier, reference-bank traffic or stack shortcut.
-- Original fixture capture, native output and planned-JAR checks are UNRUN;
-- actual one-formal direct-literal shape must be proved before qualification.
module Int64ArithmeticLiteral (projectInt64ArithmeticLiteralPlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import qualified LowerAddLiteral as Literal (checkLitInt64)
import PlanAdmission (WantedWorker (..))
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

-- Close the identity shape before using Gate.Ident's full six-field Eq.
-- Qualified selections still use the existing unique top-level selector;
-- identities of formal and operand must agree in EVERY field.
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

-- Gate the int64 number tag, then reuse the existing canonical signed-int64
-- parser over a tag-substituted copy. The shared parser's broad input API is
-- not widened or modified, and never sees an unbounded/non-ASCII operand or
-- an [int]-typed literal from this gate.
int64Literal :: JVal -> Either String Integer
int64Literal value = do
  fields <- object "operand.lit" value
  unless (namesMatchSet ["l", "type", "value"] (map fst fields))
    (Left "int64 literal must have exactly l/type/value keys")
  tag <- text "l" fields
  rep <- text "type" fields
  unless (tag == "number" && rep == "int64")
    (Left "operand.lit is not an int64 number literal")
  digits <- text "value" fields
  unless (int64TextBounds digits)
    (Left "int64 literal exceeds canonical ASCII int64 text bounds")
  Literal.checkLitInt64
    (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])])

operand :: Ident -> JVal -> Either String ([Op], Bool)
operand onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- int64Literal literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or int64 lit"

-- | Pure admission plus physical emission. The sole input/result is w[0];
-- MethodRef has no unused second bank. No document or source bytes are hashed
-- here: emitAdmission retains caller assertions, and validatePlan checks ABI.
projectInt64ArithmeticLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectInt64ArithmeticLiteralPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  case mName method of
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
  onlyFormal <- case args of
    [one] -> formal one
    _ -> Left "worker arity is not exactly one Int64# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusInt64#") -> Right OLAdd
    ("primop", "subInt64#") -> Right OLSub
    ("primop", "timesInt64#") -> Right OLMul
    _ -> Left ("operation is not direct Int64# plusInt64#/subInt64#/timesInt64#: " ++ opKind ++ " " ++ opName)
  int64Rep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand onlyFormal a
      (right, rightLiteral) <- operand onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "unary int64-literal body requires exactly one formal var and one literal")
      Right (left ++ right)
    _ -> Left "binary operation arity is not two"
  let code = assemblePlan
        [ [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        , loads
        , [physical, OLStore 4]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
