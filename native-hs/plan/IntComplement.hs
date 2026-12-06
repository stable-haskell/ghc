-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission/lowering of an ORIGINAL direct unary notI# worker.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation and bounded input. Established providers bind original source/doc
-- bytes; hash arguments are assertions, not semantic or execution proofs.
-- MethodRef supplies the actual compiler-recorded owner/entry label, and the
-- unchanged downstream bridge checks it. Parent routing enforces sole bank0.
--
-- Exact closed/reentrant qualified top[lifted], ONE ordinal local [int]
-- formal, [int] closure/op results, direct primop notI# on that exact full-ID
-- formal. No Word#, int64, boxed rep, literal, cast, capture, case/call/let or
-- dummy second argument. The existing v1 method reads w[0] into slot2,
-- computes (0-x)-1 with LONG wrap in slot4, writes w[0], returns RETURN (=2).
-- No new opcode/carrier/ABI, Java allocation or explicit-stack shortcut.
--
-- Pinned GHC primops.txt.pp IntNotOp declares notI# :: Int# -> Int# (bitwise
-- complement). This declaration is demand evidence, NOT source-shape proof.
-- Fresh original fixture capture/native/JAR execution remain UNRUN. Capture
-- must retain original direct notI# before this lane can be qualified.
module IntComplement (projectIntComplementPlan, hasNoDupsOn, identityFieldSet) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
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

identityFieldSet :: Set.Set String
identityFieldSet = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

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

intRep :: String -> Fields -> Either String ()
intRep name fields = do
  reps <- items name fields
  unless (reps == [JStr "int"]) (Left (name ++ ": expected exactly [int]"))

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

-- Close the shallow Gate reader before comparing all six identity fields.
-- This lane is ns=v, for which the schema excludes a parent field.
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
  intRep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- | No bank configuration: exactly one argument in w[0], result in w[0].
projectIntComplementPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectIntComplementPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  case mName method of
    'b' : digits | canonicalOrd digits -> Right ()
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
  argument <- case args of
    [only] -> formal only
    _ -> Left "worker arity is not exactly one Int# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == "notI#")
    (Left ("operation is not direct notI#: " ++ opKind ++ " " ++ opName))
  intRep "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "notI# operand must contain exactly one var"
    _ -> Left "notI# arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLdcLong 0, OLLoad 2, OLSub, OLdcLong 1, OLSub, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
