-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary jvm64 Word64#/Word# bit reinterpretation, no conversion op.
--
-- Caller prerequisites: pinned canonical/schema/header/semantic validation,
-- jvm64 profile and bounded inputs; established raw source/document hashes;
-- actual compiler-recorded MethodRef. The parent route enforces bank0.
-- Hash arguments are provenance assertions, not semantic or freshness proof.
--
-- Exactly one qualified top[lifted], closed reentrant unary worker. A word64
-- formal and word result admit ONLY original word64ToWord#; a word formal and
-- word64 result admit ONLY original wordToWord64#. Closure type_reps and direct
-- op result_reps must both agree. The sole operand is the exact full local
-- formal identity. No literal, box, Int64, case, let, call or capture.
--
-- Pinned GHC source2c2ebfa8 compiler/GHC/Builtin/primops.txt.pp:660,661
-- declares word64ToWord# Word64#->Word# and wordToWord64# Word#->Word64#.
-- Existing Java IntFamily122/WordFamily93 uses unary empty emitters. On the
-- caller-bound jvm64 profile these preserve ALL64bits; no truncation,
-- signextension or new opcode is justified. Inputbank0->slot2,
-- copylong->resultslot4, resultbank0 and explicit Abi.RETURN2 use existing
-- physical IR only.
--
-- Actual direct top-level envelope remains a fresh-capture condition. Pinned
-- nested nodes/type declarations are not proof of this source fixture's
-- capture, and synthetic checks are not an independent native/JAR oracle.
module Word64Cast (projectWord64ToWordPlan, projectWordToWord64Plan, object, field, fieldsMap) where

import Control.Monad (unless)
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
projectWord64ToWordPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWord64ToWordPlan = projectCast "word64ToWord#" "word64" "word"

projectWordToWord64Plan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWordToWord64Plan = projectCast "wordToWord64#" "word" "word64"

-- Both exported entry points fix direction and the ORIGINAL source op; this
-- shared implementation is private and cannot widen the admitted vocabulary.
projectCast :: String -> String -> String -> WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectCast originalOp inputRep outputRep want method docHash sourceHash doc = do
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
  singleRep outputRep "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal inputRep only
    _ -> Left "worker arity is not exactly one primitive formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == originalOp)
    (Left ("operation is not direct " ++ originalOp ++ ": " ++ opKind ++ " " ++ opName))
  singleRep outputRep "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "cast operand must contain exactly one var"
    _ -> Left "cast arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
