-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native Int# shift by a dynamic count, frozen native-plan-v1.3 seam.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic validation,
-- bounded original input, established raw source/document hashes and exact
-- compiler-recorded MethodRef; parent routing enforces binary bank (0,1). Hash
-- arguments are assertions, not independent input/freshness/semantic proof.
-- Qualified top[lifted], closed/reentrant, TWO ordinal local [int] formals,
-- [int] closure/op result. Direct ORIGINAL uncheckedIShiftL#/RA#/RL# only;
-- EXACT operand order is sole full-formal value var then sole full-formal
-- count var. Each entry point admits ONLY its exact original primop:
-- projectDynShiftLIntPlan/uncheckedIShiftL#, projectDynShiftRAIntPlan/
-- uncheckedIShiftRA#, projectDynShiftRLIntPlan/uncheckedIShiftRL#.
-- Literal counts, iload-fed counts, stores/reloads, general conversions,
-- wrong ops/reps, and non-direct shapes all refuse. No JSTG rewriting.
--
-- Pinned GHC2c2ebfa8 primops.txt.pp865--873: outside0..wordsize-1 is undefined.
-- The source gate never adopts JVM masked-count behavior for those values;
-- claims stay inside native-defined 0..63, masking is implementation fact.
--
-- Required provider (committed at author base): emitAdmissionV13, OL2I,
-- OLShl/OLShr/OLUShr, planGateV13 and the shared typed validators' adjacent
-- lload/l2i/shift template rule. This module does not implement/widen the
-- shared checks. Stack LONG,LONG->INT->LONG; count uses the adjacent OL2I
-- conversion (no OLdcInt carrier). Value w0->slot2, count w1->slot4, result
-- slot6->w0, explicit RETURN2, 23ops, existing caps.
module IntShift
  (projectDynShiftLIntPlan
  , projectDynShiftRAIntPlan
  , projectDynShiftRLIntPlan, hasNoDupsOn, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmissionV13)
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

-- Gate.readIdent carries all six fields, but deliberately accepts shallow
-- shapes. Close the value-identity shape here before using its full Eq.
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

-- Exact source order and full identifiers: the value operand must be the
-- first formal and the count operand the second formal. Any literal leaf
-- (dynamic-iload shape excluded at the source level alike) refuses here.
formalOperands :: (Ident, Ident) -> [JVal] -> Either String ()
formalOperands (valueFormal, countFormal) values = case values of
  [value, count] -> do
    checkVar "shift value" valueFormal value
    checkVar "shift count" countFormal count
  _ -> Left "shift operation arity is not two"
  where
    checkVar site onlyFormal operand = do
      fields <- object site operand
      case fields of
        [("var", variable)] -> do
          ident <- valueIdent (site ++ ".var") variable
          unless (ident == onlyFormal) (Left (site ++ ".var is not the exact formal identity"))
        _ -> Left (site ++ " must contain exactly one formal var")

-- | Pure source admission and explicit v1.3 physical emission. MethodRef
-- carries no bank mapping; the fixed banks are value w[0] and count w[1]
-- with the single result in w[0].
projectDynShift :: String -> Op -> WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectDynShift opName physical want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV13 worker docHash sourceHash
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
  intRep "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      valueFormal <- formal a
      countFormal <- formal b
      unless (valueFormal /= countFormal) (Left "worker has duplicate formal identities")
      Right (valueFormal, countFormal)
    _ -> Left "worker arity is not exactly two Int# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  actualName <- text "name" operation
  unless ((opKind, actualName) == ("primop", opName))
    (Left ("operation is not direct Int# " ++ opName ++ ": " ++ opKind ++ " " ++ actualName))
  intRep "result_reps" body
  values <- items "args" body
  formalOperands formals values
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , [OLLoad 2, OLLoad 4, OL2I, physical, OLStore 6]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- | Dynamic-count logical-left shift over two Int# formals.
projectDynShiftLIntPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectDynShiftLIntPlan = projectDynShift "uncheckedIShiftL#" OLShl

-- | Dynamic-count arithmetic-right shift over two Int# formals.
projectDynShiftRAIntPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectDynShiftRAIntPlan = projectDynShift "uncheckedIShiftRA#" OLShr

-- | Dynamic-count logical-right shift over two Int# formals.
projectDynShiftRLIntPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectDynShiftRLIntPlan = projectDynShift "uncheckedIShiftRL#" OLUShr
