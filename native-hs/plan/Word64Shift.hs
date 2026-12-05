-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native Word64# shift by a dynamic Int# count, native-plan-v1.3.
--
-- Caller prerequisites: bounded original pinned-jvm64 document with completed
-- canonical/schema/header/semantic validation, established raw source/document
-- hashes and compiler-recorded MethodSpec. Hashes here are assertions, not
-- independent freshness/semantic proof. Parent routing enforces binary banks.
-- Exact qualified top[lifted], closed/reentrant TWO ordinal locals [word64]
-- value and [int] count formals, [word64] closure/op result. Direct ORIGINAL
-- uncheckedShiftL64#/uncheckedShiftRL64# only (each document admits exactly
-- one; there is no Word64# arithmetic-right variant); ordered exact
-- full-formal value var THEN full-formal count var. Int/Word/narrow reps,
-- literal counts, swapped/iload-fed/stored counts, general conversions,
-- captures, cases and calls refuse. No JSTG rewriting or masked-count
-- extension.
--
-- Pinned GHC2c2ebfa8 primops.txt.pp rows 694--695 declare
-- Word64# -> Int# -> Word64#, undefined outside0..63. Fresh fixture capture
-- remains a shape BET; synthetic controls do not prove an original direct
-- worker was produced. Provider 7de96384 supplies emitAdmissionV13,
-- OLShl/OLUShr, OL2I, planGateV13 and the shared adjacent lload/l2i/shift
-- template policy. LONG,LONG->INT conversion then LONG,INT->LONG shift;
-- value bank0->slot2, count bank1->slot4, result slot6->bank0, explicit
-- RETURN2,23ops. This module does not widen any shared validator.
module Word64Shift
  ( projectWord64ShiftPlan
  , object, field, fieldsMap, assemble) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV13)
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

singleRep :: String -> String -> Fields -> Either String ()
singleRep expected name fields = do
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
formal rep value = do
  fields <- object "formal" value
  singleRep rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Exact source order and full identifier of one operand position.
formalVariable :: String -> Ident -> JVal -> Either String ()
formalVariable site onlyFormal value = do
  fields <- object site value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent (site ++ ".var") variable
      unless (ident == onlyFormal) (Left (site ++ ".var is not the exact formal identity"))
    _ -> Left (site ++ " must contain exactly one formal var")

-- | Pure source admission and explicit v1.3 physical emission. MethodSpec
-- carries the compiler-resolved owner/entry label but cannot remap banks;
-- value arrives in w[0], count in w[1], and the single result returns
-- in w[0]. Only uncheckedShiftL64# and uncheckedShiftRL64# are admitted;
-- any other source op (including any arithmetic-right variant) refuses.
projectWord64ShiftPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectWord64ShiftPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV13 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "Word64# value/count banks must be exactly (0,1)")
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
  singleRep "word64" "type_reps" rhs
  args <- items "args" rhs
  (valueFormal, countFormal) <- case args of
    [value, count] -> do
      valueIdentified <- formal "word64" value
      countIdentified <- formal "int" count
      unless (valueIdentified /= countIdentified) (Left "worker has duplicate formal identities")
      Right (valueIdentified, countIdentified)
    _ -> Left "worker arity is not exactly two Word64#/Int# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "uncheckedShiftL64#") -> Right OLShl
    ("primop", "uncheckedShiftRL64#") -> Right OLUShr
    _ -> Left ("operation is not direct uncheckedShiftL64#/uncheckedShiftRL64#: " ++ opKind ++ " " ++ opName)
  singleRep "word64" "result_reps" body
  values <- items "args" body
  case values of
    [variable, counter] -> do
      formalVariable "shift value" valueFormal variable
      formalVariable "shift count" countFormal counter
    _ -> Left "shift operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , [OLLoad 2, OLLoad 4, OL2I, physical, OLStore 6]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
