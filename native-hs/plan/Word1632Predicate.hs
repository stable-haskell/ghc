-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned direct Word16#/Word32# predicates returning Int# 0/1.
--
-- Caller prerequisites: bounded pinned input plus full canonical/schema/
-- header/semantic validation, actual source/document byte hashes and the
-- compiler-recorded MethodSpec target. This is a worker projector, not a
-- validator/hash provider; binding assertions are not equivalence proofs.
--
-- Pinned primops.txt.pp:490-495 and 600-605 declare the twelve original
-- two-word comparison operations. Primops.Spec keeps WORD16/WORD32 distinct.
-- The unchanged SizedFamily ABI uses zero-extended LONG carriers in
-- [0,65535]/[0,4294967295]; ordinary signed lcmp implements their unsigned
-- order directly. No Word64 bias, input mask, representation or gate is added.
--
-- Admit only a closed/reentrant/lifted top worker, two distinct ordered local
-- full value identities, exact [word16]/[word32] formals bound to the original
-- op's private table row, and exact [int] closure/op result reps. Literals,
-- captures, permutations, repeated source args, casts and nested bodies refuse.
-- Haskell emits the complete bounded forward-only v1 method, owning word-bank
-- transfers, long locals, 0/1 arms, empty joins and RETURN2. No Java-side
-- lowering decision, carrier, opcode or runtime operation is introduced.
module Word1632Predicate (projectWord1632PredicatePlan, object, field, fieldsMap, assemble) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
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

string :: String -> JVal -> Either String String
string _ (JStr value) = Right value
string site _ = Left (site ++ ": expected string")

array :: String -> JVal -> Either String [JVal]
array _ (JArr values) = Right values
array site _ = Left (site ++ ": expected array")

text :: String -> Fields -> Either String String
text name fields = field name fields >>= string name

items :: String -> Fields -> Either String [JVal]
items name fields = field name fields >>= array name

exactRep :: String -> String -> Fields -> Either String ()
exactRep expected name fields = do
  reps <- items name fields
  unless (reps == [JStr expected]) (Left (name ++ ": expected exactly [" ++ expected ++ "]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

canonicalOrd :: String -> Bool
canonicalOrd "0" = True
canonicalOrd digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalOrd [] = False

-- Gate.readIdent carries all six fields, but deliberately accepts shallow
-- shapes. Close the value-identity shape here before using its full Eq.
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

formal :: String -> JVal -> Either String Ident
formal expected value = do
  fields <- object "formal" value
  exactRep expected "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Full identity equality includes ordinal, namespace and qualification;
-- a same-short-name impostor cannot change either ordered source operand.
operand :: Ident -> Int -> JVal -> Either String [Op]
operand expected slot value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      unless (ident == expected) (Left "operand.var is not the exact ordered formal identity")
      Right [OLLoad slot]
    _ -> Left "operand must contain exactly one var"

-- Closed original-op/rep/control table. Physical operand reversal for
-- gt/le is lowering, not permission to permute the original source operands.
-- | Closed original-op/rep/control mapping: one equation per row, no
-- linear association-list scan (See Note [B3 Plan Word Arith Perf]).
comparison :: String -> Maybe (String, Bool, String -> Op, Integer, Integer)
comparison "eqWord16#" = Just ("word16", False, OIfeq, 1, 0)
comparison "neWord16#" = Just ("word16", False, OIfeq, 0, 1)
comparison "ltWord16#" = Just ("word16", False, OIflt, 1, 0)
comparison "leWord16#" = Just ("word16", True, OIflt, 0, 1)
comparison "gtWord16#" = Just ("word16", True, OIflt, 1, 0)
comparison "geWord16#" = Just ("word16", False, OIflt, 0, 1)
comparison "eqWord32#" = Just ("word32", False, OIfeq, 1, 0)
comparison "neWord32#" = Just ("word32", False, OIfeq, 0, 1)
comparison "ltWord32#" = Just ("word32", False, OIflt, 1, 0)
comparison "leWord32#" = Just ("word32", True, OIflt, 0, 1)
comparison "gtWord32#" = Just ("word32", True, OIflt, 1, 0)
comparison "geWord32#" = Just ("word32", False, OIflt, 0, 1)
comparison _ = Nothing

-- | Fixed ABI: inputs w[0]/w[1], result w[0], long locals 2/4/6.
projectWord1632PredicatePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectWord1632PredicatePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-word argument banks must be exactly (0,1)")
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
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "operation kind is not primop")
  (rep, swapped, branch, taken, fall) <- maybe
    (Left ("operation is not a direct Word16#/Word32# comparison: " ++ opName))
    Right (comparison opName)
  exactRep "int" "type_reps" rhs
  exactRep "int" "result_reps" body
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- formal rep a
      second <- formal rep b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two matching word formals"
  values <- items "args" body
  loads <- case values of
    [a, b] -> do
      left <- operand (fst formals) 2 a
      right <- operand (snd formals) 4 b
      Right (assemble (if swapped then [right, left] else [left, right]))
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , loads
        , [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
           , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
           , OLdcLong taken, OLStore 6
           , OLabel "predicate_join" [0, 1, 2, 4, 6] ]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
