-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native Word64# shift by an exact literal Int# count, native-plan-v1.2.
--
-- Caller prerequisites: bounded original pinned-jvm64 document with completed
-- canonical/schema/header/semantic validation, established raw source/document
-- hashes and compiler-recorded MethodRef. Hashes here are assertions, not
-- independent freshness/semantic proof. Parent routing enforces unary bank0.
-- Exact qualified top[lifted], closed/reentrant ONE ordinal local [word64]
-- formal, [word64] closure/op result. Direct ORIGINAL uncheckedShiftL64#/
-- uncheckedShiftRL64#; ordered exact full-formal var THEN number/int ASCII
-- canonical count0..63. Int/Word/narrow reps, arithmetic-right/dynamic/
-- swapped counts, captures, cases and calls refuse. No JSTG rewriting or
-- masked-count extension.
--
-- Pinned GHC2c2ebfa8 primops.txt.pp rows 694--695 declare
-- Word64# -> Int# -> Word64#, undefined outside0..63. Fresh fixture capture
-- remains a shape BET; synthetic controls do not prove an original direct
-- worker was produced. Provider c137601c30ba98869c02337787457a2c55fd5757
-- supplies emitAdmissionV12, OLShl/OLUShr, planGateV12 and the shared adjacent
-- OLdcInt0..63 policy. LONG,INT->LONG preserves unsigned 64-bit bits;
-- bank0->slot2, result4->bank0, explicit RETURN2,17ops. This module does not
-- widen any shared validator.
module Word64ShiftLiteral (projectWord64ShiftLiteralPlan, object, field, fieldsMap, assemble, decimalValue) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmissionV12)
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

word64Rep :: String -> Fields -> Either String ()
word64Rep name fields = do
  reps <- items name fields
  unless (reps == [JStr "word64"]) (Left (name ++ ": expected exactly [word64]"))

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

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  word64Rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Exact source order and full identifier, independent of the count leaf.
formalVariable :: Ident -> JVal -> Either String ()
formalVariable onlyFormal value = do
  fields <- object "shift value" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "shift value.var" variable
      unless (ident == onlyFormal) (Left "shift value.var is not the sole exact formal identity")
    _ -> Left "shift value must contain exactly one formal var"

-- Closed exact literal shape and at most TWO ASCII digits before arithmetic.
-- Canonical0..63 is the GHC-defined range on the bound64bit machine model.
shiftCount :: JVal -> Either String Integer
shiftCount value = do
  fields <- object "shift count" value
  literal <- case fields of
    [("lit", node)] -> object "shift count.lit" node
    _ -> Left "shift count must contain exactly one literal"
  unless (Set.size (Set.fromList (map fst literal)) == 3
      && Set.fromList (map fst literal) `Set.isSubsetOf` Set.fromList ["l", "type", "value"])
    (Left "shift count literal must have exactly l/type/value keys")
  tag <- text "l" literal
  rep <- text "type" literal
  unless (tag == "number" && rep == "int") (Left "shift count is not number/int")
  digits <- text "value" literal
  unless (length digits <= 2 && canonical digits)
    (Left "shift count is not canonical bounded ASCII decimal")
  let number = decimalValue digits
  unless (number <= 63) (Left "shift count is outside0..63")
  Right number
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

-- | Pure source admission and explicit v1.2 physical emission. MethodRef
-- carries no bank mapping; the sole argument and result both occupy w[0].
projectWord64ShiftLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWord64ShiftLiteralPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV12 worker docHash sourceHash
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
    [a] -> formal a
    _ -> Left "worker arity is not exactly one Word64# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "uncheckedShiftL64#") -> Right OLShl
    ("primop", "uncheckedShiftRL64#") -> Right OLUShr
    _ -> Left ("operation is not direct Word64# uncheckedShiftL64#/RL64#: " ++ opKind ++ " " ++ opName)
  word64Rep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [variable, literal] -> do
      formalVariable onlyFormal variable
      count <- shiftCount literal
      Right [OLLoad 2, OLdcInt count]
    _ -> Left "shift operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , loads
        , [physical, OLStore 4]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
