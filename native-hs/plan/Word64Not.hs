-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure conditional admission/lowering of an ORIGINAL direct unary not64#.
--
-- Caller prerequisites: pinned canonical/schema/header/semantic validation,
-- jvm64 machine profile and bounded input. Established providers bind the
-- exact source/document bytes; hash arguments are assertions, not proofs.
-- MethodSpec carries the actual compiler-recorded owner/entry label, which
-- the unchanged downstream bridge checks. The single live argument bank is
-- fixed at w[0]: msBankX must be 0 and the emission hardcodes bank index 0,
-- so the spec cannot remap traffic. msBankY names no second formal and is
-- inert here (no second bank read exists to remap).
--
-- Exactly one qualified, closed reentrant Word64# -> Word64# closure; binder
-- [lifted], ordinal-bearing local [word64] formal, type_reps/result_reps
-- [word64], direct primop not64# on that exact full local identity. No
-- literal, coercion, boxed Word64, narrow/wide relabeled rep, capture, case,
-- call or let is admitted. Slot 2 receives w[0], slot 4 receives the
-- XOR-against-all-ones result over existing old IR (OLLoad 2, OLdcLong (-1),
-- OLXor with the frozen v1.1 LONG,LONG->LONG carrier), then w[0] receives
-- that result and the block returns Abi.RETURN (=2). All physical
-- instructions, slots and bank transfer are Haskell-owned, with no RTS call,
-- reference-bank mutation, image allocation, new opcode, new carrier, new
-- bank, registration or shared-op change.
--
-- Pinned GHC source pin2c2eb primops.txt.pp row 692 declares not64# as the
-- unary Word64# complement operator. That declaration is demand evidence,
-- NOT source-shape proof. Fresh pinned capture of fixtures/not/Main.hs must
-- confirm the ORIGINAL direct body before this projector is accepted or
-- wired. Pure synthetic checks do not supply that capture or native/JAR
-- qualification. Abandon (never synthesize) any producer shape the pinned
-- frontend does not emit.
module Word64Not (projectWord64NotPlan, object, field, fieldsMap) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 replaces the quadratic admission idioms shared by the
-- Word#/Word8#/Word16#/Word32#/Word64# plan projectors with single-pass
-- @O(N log N)@ builders: 'object' detects duplicate keys with a strict
-- 'Set' probe instead of @nub@, 'field' resolves keys through a strict
-- 'Map' instead of repeated linear 'lookup' scans, and identity membership
-- uses 'Set' subset probes instead of @`elem`@ filters. This projector
-- emits a single literal fragment, so no fragment combiner is needed.
-- Outputs and refusal verdicts are byte-identical.
fieldsMap :: Fields -> Map.Map String JVal
fieldsMap = Map.fromList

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
-- This lane is ns=v, for which the schema excludes a parent field.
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

-- | Pure source admission plus physical emission. The production argument is
-- w[0], with the result in w[0]; MethodSpec cannot remap this bank.
projectWord64NotPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectWord64NotPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0)
    (Left "single-Word64# argument bank must be exactly 0")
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
  word64Rep "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal only
    _ -> Left "worker arity is not exactly one Word64# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == "not64#")
    (Left ("operation is not direct not64#: " ++ opKind ++ " " ++ opName))
  word64Rep "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "not64# operand must contain exactly one var"
    _ -> Left "not64# arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLdcLong (-1), OLXor, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
