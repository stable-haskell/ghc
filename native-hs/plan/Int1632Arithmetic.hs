-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned admission and physical lowering for the six direct
-- Int16#/Int32# add, subtract, and multiply primops.
--
-- This is a narrow worker gate, not a JSTG validator. Callers supply the
-- hashes of the actual source and fully validated document, plus the actual
-- compiler-recorded method target. The operation and signed width are
-- derived together from the selected document's direct primop and reps; no
-- caller-selected family or relabelled source enters this projection.
--
-- A surviving worker is closed, reentrant, lifted, and has two distinct
-- ordinal-bearing local formals in original order. Physical arithmetic uses
-- the existing LONG bank and v1.2 literal shift operations to sign-extend
-- exactly 16 or 32 result bits. No new op, gate, ABI, bank, or Java lowering
-- decision is introduced.
module Int1632Arithmetic (projectInt1632ArithmeticPlan, hasNoDupsOn, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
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

data Arithmetic = Add | Subtract | Multiply
  deriving (Eq, Show)

data Case = Case
  { caseName :: String
  , caseRep :: String
  , caseWidth :: Int
  , caseArithmetic :: Arithmetic
  }

cases :: [Case]
cases =
  [ Case "plusInt16#" "int16" 16 Add
  , Case "subInt16#" "int16" 16 Subtract
  , Case "timesInt16#" "int16" 16 Multiply
  , Case "plusInt32#" "int32" 32 Add
  , Case "subInt32#" "int32" 32 Subtract
  , Case "timesInt32#" "int32" 32 Multiply
  ]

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

rep :: String -> String -> Fields -> Either String ()
rep name expected fields = do
  reps <- items name fields
  unless (reps == [JStr expected])
    (Left (name ++ ": expected exactly [" ++ expected ++ "]"))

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

-- Gate.readIdent deliberately accepts shallow shapes. Close the identity
-- vocabulary before relying on Ident's full equality.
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

orderedOperand :: Ident -> Int -> JVal -> Either String [Op]
orderedOperand expected slot value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      unless (ident == expected) (Left "operand.var is not the exact ordered formal identity")
      Right [OLLoad slot]
    _ -> Left "operand must contain exactly one var"

physicalOp :: Arithmetic -> Op
physicalOp Add = OLAdd
physicalOp Subtract = OLSub
physicalOp Multiply = OLMul

-- | Project an actual selected worker to the fixed LONG-bank ABI.
projectInt1632ArithmeticPlan
  :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectInt1632ArithmeticPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV12 worker docHash sourceHash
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
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- formalFromRhs rhs a
      second <- formalFromRhs rhs b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two same-width signed Int# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  selected <- case [candidate | candidate <- cases, caseName candidate == opName] of
    [candidate] | opKind == "primop" -> Right candidate
    _ -> Left ("operation is not one of the six direct sized arithmetic primops: "
      ++ opKind ++ " " ++ opName)
  rep "type_reps" (caseRep selected) rhs
  rep "result_reps" (caseRep selected) body
  values <- items "args" body
  loads <- case values of
    [a, b] -> (++) <$> orderedOperand (fst formals) 2 a
                     <*> orderedOperand (snd formals) 4 b
    _ -> Left "binary operation arity is not two"
  let width = caseWidth selected
      shift = toInteger (64 - width)
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , loads
        , [ physicalOp (caseArithmetic selected)
          , OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore 6
          ]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
  where
    readBank index target =
      [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]

    formalFromRhs rhs value = do
      rawReps <- items "type_reps" rhs
      rawRep <- case rawReps of
        [JStr name] | name == "int16" || name == "int32" -> Right name
        _ -> Left "worker type_reps is not exactly one supported signed width"
      formal rawRep value
