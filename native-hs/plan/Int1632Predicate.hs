-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned lowering of direct Int16#/Int32# comparison workers.
--
-- Pinned primops.txt.pp declares each eq/ne/lt/le/gt/ge operation as
-- IntN# -> IntN# -> Int#. Formals retain their exact [int16] or [int32]
-- rep; both closure type_reps and op result_reps are [int]. Existing signed
-- narrow values occupy sign-extended LONG words, so the frozen v1 comparison
-- plan uses lcmp plus ifeq/iflt and a 0/1 LONG result in Fiber.w[0].
-- No plan opcode, gate, carrier, bank, Java lowering, or ABI changes.
--
-- Caller prerequisites: bounded document bytes have passed the complete
-- canonical/schema/header/semantic JSTG validator. Supplied hashes bind
-- those bytes but do not validate them; MethodSpec is the separately resolved
-- compiler target, checked again by the unchanged Java bridge.
--
-- Admit only one closed, reentrant, lifted top-level worker with two distinct
-- ordered ordinal-bearing local formals whose rep exactly matches the named
-- operation, and an [int] result. Captures, cases, calls, literals, arithmetic,
-- mixed-width operands, and rep mismatches refuse.
module Int1632Predicate (projectInt1632PredicatePlan, hasNoDupsOn, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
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

assemblePlan :: [[Op]] -> [Op]
assemblePlan = concat

type Fields = [(String, JVal)]
data Relation = Equal | NotEqual | Less | LessEqual | Greater | GreaterEqual
  deriving (Eq, Show)

type PredicateSpec = (String, Relation)

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | hasNoDupsOn (map fst fields) = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

field :: String -> Fields -> Either String JVal
field name fields = maybe (Left ("missing field: " ++ name)) Right (lookup name fields)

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

expectRep :: String -> String -> Fields -> Either String ()
expectRep expected name fields = do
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

-- Gate.readIdent accepts shallow identity shapes; close them before full Eq.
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
formal rep value = do
  fields <- object "formal" value
  expectRep rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

operand :: Ident -> Int -> JVal -> Either String [Op]
operand expected slot value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == expected then Right [OLLoad slot]
        else Left "operand.var is not the exact ordered formal identity"
    _ -> Left "operand must contain exactly one formal var"

-- This closed table is selected only from the original primop name. It binds
-- each name to exactly one source rep and relation; callers cannot choose a
-- width/family independently of the exported operation.
predicateSpec :: String -> Either String PredicateSpec
predicateSpec name = case name of
  "eqInt16#" -> Right ("int16", Equal)
  "neInt16#" -> Right ("int16", NotEqual)
  "ltInt16#" -> Right ("int16", Less)
  "leInt16#" -> Right ("int16", LessEqual)
  "gtInt16#" -> Right ("int16", Greater)
  "geInt16#" -> Right ("int16", GreaterEqual)
  "eqInt32#" -> Right ("int32", Equal)
  "neInt32#" -> Right ("int32", NotEqual)
  "ltInt32#" -> Right ("int32", Less)
  "leInt32#" -> Right ("int32", LessEqual)
  "gtInt32#" -> Right ("int32", Greater)
  "geInt32#" -> Right ("int32", GreaterEqual)
  _ -> Left ("operation is not an admitted direct Int16#/Int32# predicate: " ++ name)

-- | Pure admission and complete physical emission using the unchanged v1 ABI.
projectInt1632PredicatePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectInt1632PredicatePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-sized-Int# argument banks must be exactly (0,1)")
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
  expectRep "lifted" "reps" binder
  rhsValue <- field "rhs" entryFields
  rhs <- object "rhs" rhsValue
  kind <- text "kind" rhs
  unless (kind == "closure") (Left "rhs.kind is not closure")
  checkUpdateReentrant rhsValue
  free <- items "free" rhs
  unless (null free) (Left "worker has free variables")
  args <- items "args" rhs
  body <- field "body" rhs >>= object "rhs.body"
  unless (text "e" body == Right "op") (Left "worker body is not a direct op")
  operation <- field "op" body >>= object "rhs.body.op"
  unless (text "k" operation == Right "primop") (Left "predicate is not a primop")
  opName <- text "name" operation
  (rep, relation) <- predicateSpec opName
  expectRep "int" "type_reps" rhs
  expectRep "int" "result_reps" body
  formals <- case args of
    [a, b] -> do
      first <- formal rep a
      second <- formal rep b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two sized-Int# formals"
  values <- items "args" body
  sourceCode <- case values of
    [a, b] -> do
      left <- operand (fst formals) 2 a
      right <- operand (snd formals) 4 b
      predicateCode relation left right
    _ -> Left "binary comparison arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , sourceCode
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan

predicateCode :: Relation -> [Op] -> [Op] -> Either String [Op]
predicateCode relation left right = case relation of
  Equal -> Right (emit (left ++ right) OIfeq 1 0)
  NotEqual -> Right (emit (left ++ right) OIfeq 0 1)
  Less -> Right (emit (left ++ right) OIflt 1 0)
  LessEqual -> Right (emit (right ++ left) OIflt 0 1)
  Greater -> Right (emit (right ++ left) OIflt 1 0)
  GreaterEqual -> Right (emit (left ++ right) OIflt 0 1)
  where
    emit :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
    emit loads branch taken fall = assemblePlan
      [ loads
      , [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
        , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
        , OLdcLong taken, OLStore 6
        , OLabel "predicate_join" [0, 1, 2, 4, 6]
        ]
      ]
