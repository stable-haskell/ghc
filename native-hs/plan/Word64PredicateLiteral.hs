-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary Word64# predicate with exactly one unsigned literal.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation, bounded original inputs, established raw source/document hashes
-- and the exact compiler-recorded MethodRef. Parent routing enforces bank0.
-- Exact closed/reentrant qualified top[lifted], ONE ordinal local [word64]
-- formal, [int] closure/op result, direct ORIGINAL
-- eqWord64#/neWord64#/ltWord64#/leWord64#/gtWord64#/geWord64# with exactly one sole full-formal
-- var and one canonical unsigned word64 literal, either operand position.
-- Source order is preserved, including literal-first comparisons. Canonical
-- unsigned ASCII decimal 0..2^64-1 becomes the identical signed64 OLdcLong
-- bit pattern. Both-var, both-literal, two-formal wrappers, captures,
-- calls/cases/other reps refuse.
--
-- UNSIGNED comparison via bias+lcmp exactly as the Word64Predicate lane
-- does: equality reuses the existing unbiased lcmp+ifeq mapping; the four
-- order operations reuse the existing v1 unsigned-order sign mapping
-- (wrapped bias addition of -2^63 on BOTH sides, then the existing
-- less-than branch with operand swap as required). Result arms contain LONG
-- 0/1, since Int# occupies a Fiber word lane. Existing LONG slots 2/4,
-- bank0 traffic and RETURN2 only; no new IR/opcode/ABI/Java/shared seam.
--
-- PROOF OBLIGATION (first deliverable gate): the actual one-formal
-- direct-literal predicate envelope must be demonstrated by fresh pinned
-- capture of fixtures/predicate-literal/Main.hs before admission is claimed.
-- That capture, native output and planned-JAR checks are UNRUN; synthetic
-- documents below are refusal/admission models, never producer evidence.
-- Abandon shapes GHC does not emit; no synthetic qualification.
module Word64PredicateLiteral (projectWord64PredicateLiteralPlan, object, field, fieldsMap, assemble, decimalValue) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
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

word64Rep :: String -> Fields -> Either String ()
word64Rep name fields = do
  reps <- items name fields
  unless (reps == [JStr "word64"]) (Left (name ++ ": expected exactly [word64]"))

intRep :: String -> Fields -> Either String ()
intRep name fields = do
  reps <- items name fields
  unless (reps == [JStr "int"]) (Left (name ++ ": expected exactly [int]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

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
word64Literal :: JVal -> Either String Integer
word64Literal value = do
  fields <- object "operand.lit" value
  unless (Set.size (Set.fromList (map fst fields)) == 3
      && Set.fromList (map fst fields) `Set.isSubsetOf` Set.fromList ["l", "type", "value"])
    (Left "word64 literal must have exactly l/type/value keys")
  tag <- text "l" fields
  rep <- text "type" fields
  unless (tag == "number" && rep == "word64") (Left "literal is not number/word64")
  digits <- text "value" fields
  unless (length digits <= 20 && canonical digits)
    (Left "word64 literal is not bounded canonical unsigned ASCII decimal")
  let number = decimalValue digits
  unless (number <= 18446744073709551615) (Left "word64 literal exceeds 2^64-1")
  Right (if number <= 9223372036854775807 then number else number - 18446744073709551616)
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False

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

-- The flag records whether this leaf is a literal, without changing operand
-- order or widening the full-identity formal-variable gate.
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
projectWord64PredicateLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWord64PredicateLiteralPlan want method docHash sourceHash doc = do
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
  intRep "type_reps" rhs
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
  unless (opKind == "primop") (Left "predicate is not a primop")
  intRep "result_reps" body
  values <- items "args" body
  predicate <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand onlyFormal a
      (right, rightLiteral) <- operand onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "unary word64-predicate body requires exactly one formal var and one literal")
      predicateCode opName left right
    _ -> Left "binary operation arity is not two"
  let code = assemble
        [ [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        , predicate
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- Normalize the SOURCE predicate, never the document: EQ/NE use the unbiased
-- equality branch; LT takes the less-than arm and LE/GT swap operands rather
-- than subtracting (which would overflow). GE is the complement of LT: it
-- keeps source operand order on the less-than arm with the taken/fall results
-- swapped. The order arms bias BOTH sides by
-- wrapped addition of -2^63 first; this rotates unsigned 0..2^64-1
-- monotonically onto signed -2^63..2^63-1, including the high-bit seam.
predicateCode :: String -> [Op] -> [Op] -> Either String [Op]
predicateCode name left right = case name of
  "eqWord64#" -> Right (emit (assemble [left, right]) OIfeq 1 0)
  "neWord64#" -> Right (emit (assemble [left, right]) OIfeq 0 1)
  "ltWord64#" -> Right (emit (assemble [biased left, biased right]) OIflt 1 0)
  "gtWord64#" -> Right (emit (assemble [biased right, biased left]) OIflt 1 0)
  "leWord64#" -> Right (emit (assemble [biased right, biased left]) OIflt 0 1)
  "geWord64#" -> Right (emit (assemble [biased left, biased right]) OIflt 0 1)
  _ -> Left ("operation is not direct Word64# eqWord64#/neWord64#/ltWord64#/leWord64#/gtWord64#/geWord64#: " ++ name)
  where
    biased loads = assemble
      [ loads
      , [OLdcLong (-9223372036854775808), OLAdd]
      ]
    emit :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
    emit loads branch taken fall = assemble
      [ loads
      , [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 4
         , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2]
         , OLdcLong taken, OLStore 4
         , OLabel "predicate_join" [0, 1, 2, 4] ]
      ]
