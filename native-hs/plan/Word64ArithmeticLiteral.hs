-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary Word64# arithmetic with exactly one unsigned literal.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation, bounded original inputs, established raw source/document hashes
-- and the exact compiler-recorded MethodRef. Parent routing enforces bank0.
-- Exact closed/reentrant qualified top[lifted], ONE ordinal local [word64]
-- formal, [word64] closure/op result, direct ORIGINAL plusWord64#/
-- subWord64#/timesWord64# with exactly one sole full-formal var and one
-- number/word64 literal, either operand position. Source order is preserved,
-- including literal-minus-variable. Canonical unsigned ASCII decimal
-- 0..2^64-1 becomes OLdcLong bit-pattern wire encoding (values above the
-- signed Int64 maximum land as negative OLdcLong); existing LONG arithmetic
-- wraps modulo 2^64. Both-var, both-literal, two-formal wrappers, captures,
-- calls/cases/other reps refuse. The old T1 and binary lanes are unchanged.
--
-- Existing v1 operations only: unary slots2/result4, w[0] writeback/RETURN2.
-- No Java allocator, new carrier, reference-bank traffic or stack shortcut.
-- Original fixture capture, native output and planned-JAR checks are UNRUN;
-- actual one-formal direct-literal shape must be proved before qualification.
module Word64ArithmeticLiteral (projectWord64ArithmeticLiteralPlan, object, field, fieldsMap, assemble, exactKeys) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel hiding (exactKeys)
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 replaces the quadratic admission idioms shared by the
-- Word#/Word8#/Word16#/Word32#/Word64# plan projectors with single-pass
-- @O(N log N)@ builders: 'object' detects duplicate keys with a strict
-- 'Set' probe instead of @nub@, 'field' resolves keys through a strict
-- 'Map' instead of repeated linear 'lookup' scans, identity and exact-key
-- membership uses 'Set' subset probes instead of @`elem`@ filters, closed
-- primop tables resolve through a 'Map', and operand/code fragments combine
-- with 'assemble' (each element consed once, left-to-right) instead of
-- per-node @(++)@. Outputs and refusal verdicts are byte-identical.
fieldsMap :: Fields -> Map.Map String JVal
fieldsMap = Map.fromList

-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

-- | Closed identity attribute names (See Note [B3 Plan Word Arith Perf]).
allowedIdentityKeys :: Set.Set String
allowedIdentityKeys = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | Set.size (Set.fromList (map fst fields)) == length fields = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

field :: String -> Fields -> Either String JVal
field name fields = maybe (Left ("missing field: " ++ name)) Right (Map.lookup name (fieldsMap fields))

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

exactKeys :: String -> [String] -> Fields -> Either String ()
exactKeys site names fields =
  unless (Set.size (Set.fromList (map fst fields)) == length fields
      && length names == length fields
      && Set.fromList (map fst fields) `Set.isSubsetOf` Set.fromList names)
    (Left (site ++ ": unsupported or missing keys"))

word64Rep :: String -> Fields -> Either String ()
word64Rep name fields = do
  reps <- items name fields
  unless (reps == [JStr "word64"]) (Left (name ++ ": expected exactly [word64]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

-- | Total strict decimal accumulation via explicit recursion replacing
-- 'Data.List.foldl'' with a strict accumulator; identical values.
-- (See Note [B3 Plan Word Arith Perf]).
strictDecimal :: Integer -> String -> Integer
strictDecimal acc [] = acc
strictDecimal acc (c : rest) =
  let acc' = acc * 10 + toInteger (ord c - ord '0')
  in acc' `seq` strictDecimal acc' rest

canonicalOrd :: String -> Bool
canonicalOrd "0" = True
canonicalOrd digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalOrd [] = False

-- Close the identity shape before using Gate.Ident's full six-field Eq.
-- Qualified selections still use the existing unique top-level selector;
-- identities of formal and operand must agree in EVERY field.
valueIdent :: String -> JVal -> Either String Ident
valueIdent site value = do
  fields <- object site value
  let table = fieldsMap fields
  unless (Set.fromList (map fst fields) `Set.isSubsetOf` allowedIdentityKeys)
    (Left (site ++ ": unsupported identity field"))
  entity <- text "entity" fields
  name <- text "name" fields
  namespace <- text "ns" fields
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case Map.lookup "ord" table of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (Map.lookup "unit" table, Map.lookup "module" table) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  word64Rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Parse only bounded canonical unsigned ASCII decimal, then encode the
-- exact bit pattern as the existing signed-int64 OLdcLong wire vocabulary.
-- There is no shared Word64 literal parser to reuse, so this mirrors the
-- committed two-formal Word64# lane's local number/word64 gate verbatim.
word64Literal :: JVal -> Either String Integer
word64Literal value = do
  literalFields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] literalFields
  tag <- text "l" literalFields
  rep <- text "type" literalFields
  unless (tag == "number" && rep == "word64") (Left "literal is not number/word64")
  digits <- text "value" literalFields
  unless (length digits <= 20 && canonical digits)
    (Left "word64 literal is not bounded canonical unsigned ASCII decimal")
  let number = strictDecimal 0 digits
  unless (number <= 18446744073709551615) (Left "word64 literal exceeds 2^64-1")
  Right (if number <= 9223372036854775807 then number else number - 18446744073709551616)
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False

operand :: Ident -> JVal -> Either String ([Op], Bool)
operand onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- word64Literal literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or word64 lit"

-- | Pure admission plus physical emission. The sole input/result is w[0];
-- MethodRef has no unused second bank. No document or source bytes are hashed
-- here: emitAdmission retains caller assertions, and validatePlan checks ABI.
projectWord64ArithmeticLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWord64ArithmeticLiteralPlan want method docHash sourceHash doc = do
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
  word64Rep "type_reps" rhs
  args <- items "args" rhs
  onlyFormal <- case args of
    [one] -> formal one
    _ -> Left "worker arity is not exactly one Word64# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusWord64#") -> Right OLAdd
    ("primop", "subWord64#") -> Right OLSub
    ("primop", "timesWord64#") -> Right OLMul
    _ -> Left ("operation is not direct Word64# plusWord64#/subWord64#/timesWord64#: " ++ opKind ++ " " ++ opName)
  word64Rep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand onlyFormal a
      (right, rightLiteral) <- operand onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "unary word64-literal body requires exactly one formal var and one literal")
      Right (assemble [left, right])
    _ -> Left "binary operation arity is not two"
  let code = assemble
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
