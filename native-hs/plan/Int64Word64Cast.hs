-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Original Int64# <-> Word64# casts on the caller-bound pinned jvm64 profile.
--
-- Caller prerequisites: bounded original JSTG, full canonical/schema/header/
-- semantic validation on the matching 64-bit profile, established raw source/
-- document hashes, and actual compiler-recorded MethodRef. Parent routing owns
-- unary bank0. Hashes are bound assertions, not independent semantic or source
-- freshness proof. No claim for the 32-bit GHC machine model is made.
--
-- Exact qualified top[lifted], closed/reentrant, one ordinal local formal,
-- direct original primop on its sole exact full-ID variable, closure
-- type_reps and operation result_reps agreeing per direction: [int64] formal
-- with [word64] result admits ONLY original int64ToWord64#, and [word64]
-- formal with [int64] result admits ONLY original word64ToInt64#. Int64 and
-- Word64 remain distinct source reps; int/word/int64/word64 cross-reps,
-- literals, boxes, calls, cases, captures, and other ops refuse.
--
-- Pinned primops pin (Root RO-verified): primops.txt.pp:643 declares
-- int64ToWord64# Int64#->Word64# and primops.txt.pp:697 declares
-- word64ToInt64# Word64#->Int64#. The existing jvm64 ABI transports both reps
-- through long locals and Fiber.w:[J, and the Java SizedFamily 64-bit
-- conversions use the identity emitter, so no new IR/ABI is needed. This is
-- the unchanged 15-op copy: w0 -> slot2 -> slot4 -> w0, then explicit
-- Abi.RETURN2/IRETURN. There is no numeric conversion or extra JVM/RTS call
-- here. Existing v1 physical IR/opcodes only.
--
-- The original fixture is a future capture/native/JAR acceptance input.
-- Fresh pinned capture must prove the original op/envelope survives; no
-- synthetic document, rewritten capture or guessed worker is source evidence.
module Int64Word64Cast
  (projectInt64ToWord64Plan
  , projectWord64ToInt64Plan, hasNoDupsOn, identityFieldSet) where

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

singleRep :: String -> String -> Fields -> Either String ()
singleRep expected name fields = do
  reps <- items name fields
  unless (reps == [JStr expected]) (Left (name ++ ": expected exactly [" ++ expected ++ "]"))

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

formal :: String -> JVal -> Either String Ident
formal inputRep value = do
  fields <- object "formal" value
  singleRep inputRep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- | Sole long argument/result at w[0]; MethodRef cannot remap banks.
projectInt64ToWord64Plan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectInt64ToWord64Plan = projectCast "int64ToWord64#" "int64" "word64"

-- | Sole long argument/result at w[0]; MethodRef cannot remap banks.
projectWord64ToInt64Plan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWord64ToInt64Plan = projectCast "word64ToInt64#" "word64" "int64"

-- Both exported entry points fix direction and the ORIGINAL source op; this
-- shared implementation is private and cannot widen the admitted vocabulary.
projectCast :: String -> String -> String -> WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectCast originalOp inputRep outputRep want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  case mName method of
    'b' : digits | canonicalOrd digits -> Right ()
    _ -> Left "method name is not canonical b<label> within int32"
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
