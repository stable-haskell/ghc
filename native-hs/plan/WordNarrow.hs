-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary jvm64 Word# narrow-to-width, two-shift zero-fill lowering.
--
-- Caller prerequisites: pinned canonical/schema/header/semantic validation,
-- jvm64 profile and bounded inputs; established raw source/document hashes;
-- actual compiler-recorded MethodRef. The parent route enforces bank0.
-- Hash arguments are provenance assertions, not semantic or freshness proof.
--
-- Exactly one qualified top[lifted], closed reentrant unary worker. The sole
-- full-ID Word# formal and the Word# closure/op result admit ONLY the exact
-- original narrow8Word#/narrow16Word#/narrow32Word# bound to the entry point
-- used. The operand is the exact full local formal identity. No literal, box,
-- case, let, call, capture, dynamic count, wrong width, or other op.
--
-- Pinned GHC source 2c2ebfa8 primops.txt.pp:1097-1102 (Root RO-verified pin)
-- declares the Narrowings section Word#->Word# narrow ops. Lowering reuses
-- existing v1.2 IR only: (x << K) then LOGICAL >>> K with K=56/48/32 for
-- N=8/16/32, each shift with its OWN immediately-preceding OLdcInt K count
-- literal (K in 0..63), so the frozen checkShifts gate (each shift
-- independently count-guarded) and the Java PlanVerify shifts gate pass with
-- zero changes. Unsigned zero-fill, NOT arithmetic shift. Input bank0->slot2,
-- narrowed long->result slot4, result bank0 and explicit Abi.RETURN2 use
-- existing physical IR only; no OL2I (does not exist), no new opcode/ABI/Java.
--
-- Actual direct top-level envelope remains a fresh-capture condition. Pinned
-- nested nodes/type declarations are not proof of this source fixture's
-- capture, and synthetic checks are not an independent native/JAR oracle.
module WordNarrow
  ( projectNarrow8WordPlan
  , projectNarrow16WordPlan
  , projectNarrow32WordPlan
  , object, field, fieldsMap) where

import Control.Monad (unless)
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

-- Close the shallow Gate reader before comparing all six identity fields.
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

formal :: String -> JVal -> Either String Ident
formal inputRep value = do
  fields <- object "formal" value
  singleRep inputRep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- | No bank configuration: exactly one argument in w[0], result in w[0].
-- Keeps the low 8 bits: (x << 56) then logical >>> 56.
projectNarrow8WordPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectNarrow8WordPlan = projectNarrow "narrow8Word#" 56

-- | No bank configuration: exactly one argument in w[0], result in w[0].
-- Keeps the low 16 bits: (x << 48) then logical >>> 48.
projectNarrow16WordPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectNarrow16WordPlan = projectNarrow "narrow16Word#" 48

-- | No bank configuration: exactly one argument in w[0], result in w[0].
-- Keeps the low 32 bits: (x << 32) then logical >>> 32.
projectNarrow32WordPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectNarrow32WordPlan = projectNarrow "narrow32Word#" 32

-- All three exported entry points fix width, original op, and shift count;
-- this shared implementation is private and cannot widen the admitted
-- vocabulary. The count is a per-width constant, never document-derived.
projectNarrow :: String -> Integer -> WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectNarrow originalOp shift want method docHash sourceHash doc = do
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
  singleRep "word" "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal "word" only
    _ -> Left "worker arity is not exactly one primitive formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == originalOp)
    (Left ("operation is not direct " ++ originalOp ++ ": " ++ opKind ++ " " ++ opName))
  singleRep "word" "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "narrow operand must contain exactly one var"
    _ -> Left "narrow arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLdcInt shift, OLShl, OLdcInt shift, OLUShr, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
