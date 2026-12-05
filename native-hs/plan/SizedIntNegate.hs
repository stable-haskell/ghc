-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned admission and physical lowering for the three direct
-- sized-Int negate primops: negateInt8#, negateInt16#, negateInt32#.
--
-- This is a narrow worker gate, not a JSTG validator. Callers supply the
-- hashes of the actual source and fully validated document, plus the actual
-- compiler-recorded method target. The operation and signed width are
-- derived together from the selected document's closure reps and direct
-- primop; no caller-selected family or relabelled source enters this
-- projection.
--
-- A surviving worker is closed, reentrant, lifted, and has exactly one
-- ordinal-bearing local formal whose rep matches the op width. The operand
-- is exactly that formal: no literal, capture, case, call, or dummy second
-- argument is admitted. Physical negation uses the existing LONG bank as
-- @0 - x@ (v1.2 literal subtraction gate, full 64-bit wrap) followed by the
-- existing v1.2 literal shift pair that sign-extends exactly 8, 16, or 32
-- result bits. No new op, gate, ABI, bank, or Java lowering decision is
-- introduced. The result returns on w[0] with the explicit Fiber
-- status-2/RETURN2 leg.
module SizedIntNegate (projectSizedIntNegatePlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

data Case = Case
  { caseName :: String
  , caseRep :: String
  , caseShift :: Integer
  }

cases :: [Case]
cases =
  [ Case "negateInt8#" "int8" 56
  , Case "negateInt16#" "int16" 48
  , Case "negateInt32#" "int32" 32
  ]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | Set.size (Set.fromList (map fst fields)) == length fields = Right fields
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

rep :: String -> String -> Fields -> Either String ()
rep name expected fields = do
  reps <- items name fields
  unless (reps == [JStr expected])
    (Left (name ++ ": expected exactly [" ++ expected ++ "]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

canonicalOrd :: String -> Bool
canonicalOrd "0" = True
canonicalOrd digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalOrd [] = False

-- Gate.readIdent deliberately accepts shallow shapes. Close the identity
-- vocabulary before relying on Ident's full equality.
valueIdent :: String -> JVal -> Either String Ident
valueIdent site value = do
  fields <- object site value
  unless (all (`elem` ["entity", "module", "name", "ns", "unit", "ord"])
      (map fst fields)) (Left (site ++ ": unsupported identity field"))
  entity <- text "entity" fields
  name <- text "name" fields
  namespace <- text "ns" fields
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case lookup "ord" fields of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (lookup "unit" fields, lookup "module" fields) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualification")
  readIdent site value

formal :: String -> JVal -> Either String Ident
formal rawRep value = do
  fields <- object "formal" value
  rep "reps" rawRep fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Full identity equality includes ordinal, namespace and qualification;
-- a same-short-name impostor cannot change the ordered source operand.
-- Literals are refused: this lane admits only the exact formal.
operand :: Ident -> JVal -> Either String [Op]
operand expected value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      unless (ident == expected) (Left "operand.var is not the exact formal identity")
      Right [OLLoad 2]
    _ -> Left "operand must contain exactly one var"

-- | Project an actual selected worker to the fixed LONG-bank ABI.
projectSizedIntNegatePlan
  :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectSizedIntNegatePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV12 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0)
    (Left "single-sized-Int# argument bank must be exactly 0")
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
      && identNs binderIdent == Just (wwNs want))
    (Left "binding full qualified identity differs")
  binderReps <- items "reps" binder
  unless (binderReps == [JStr "lifted"])
    (Left "top-level closure binder reps must be [lifted]")
  rhsValue <- field "rhs" entryFields
  rhs <- object "rhs" rhsValue
  kind <- text "kind" rhs
  unless (kind == "closure") (Left "rhs.kind is not closure")
  checkUpdateReentrant rhsValue
  free <- items "free" rhs
  unless (null free) (Left "worker has free variables")
  rawReps <- items "type_reps" rhs
  rawRep <- case rawReps of
    [JStr name] | name == "int8" || name == "int16" || name == "int32" -> Right name
    _ -> Left "worker type_reps is not exactly one supported signed negate width"
  selected <- case [candidate | candidate <- cases, caseRep candidate == rawRep] of
    [candidate] -> Right candidate
    _ -> Left "worker type_reps is not exactly one supported signed negate width"
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal rawRep only
    _ -> Left "worker arity is not exactly one sized Int# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == caseName selected)
    (Left ("operation is not the direct sized negate primop for [" ++ rawRep ++ "]: "
      ++ opKind ++ " " ++ opName))
  rep "result_reps" rawRep body
  values <- items "args" body
  load <- case values of
    [only] -> operand argument only
    _ -> Left "sized negate arity is not one"
  let shift = caseShift selected
      code = [OLabel "entry" [0, 1]]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        ++ [OLdcLong 0] ++ load
        ++ [ OLSub
           , OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore 4
           ]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
