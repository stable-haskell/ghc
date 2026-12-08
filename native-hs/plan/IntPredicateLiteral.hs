-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary signed Int# predicate with exactly one literal, plan v1.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation, bounded original document/source, established hashes and the
-- compiler-recorded MethodRef. Hash arguments are assertions, not hashing
-- or semantic proof. Parent routing enforces unary bank0.
--
-- Select one qualified closed/reentrant top[lifted] closure with ONE
-- ordinal local [int] formal, rhs.type_reps/result_reps[int], and a direct
-- ORIGINAL <#, <=#, >#, >=#, ==# or /=# operation. Exactly one leaf
-- is the sole full-identity formal variable and the other is a canonical
-- signed ASCII int64 number/int literal; either source position is kept.
-- Both-var/both-literal/two-formal/case/call/capture/foreign shapes refuse.
-- Existing lcmp/iflt/ifeq/forward labels produce LONG 0/1 without subtraction
-- overflow. Slots2/4, w[0] writeback and explicit RETURN2 preserve the ABI.
-- Existing binary IntPredicate/T1/other lanes stay unchanged. The original
-- fixture is a fresh-capture shape BET, not captured JSTG or a native oracle.
module IntPredicateLiteral (projectIntPredicateLiteralPlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import Data.Char (ord)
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

namesMatchSet :: [String] -> [String] -> Bool
namesMatchSet want have =
  length want == length have && all (`Set.member` wantSet) have
  where
    wantSet = Set.fromList want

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

-- Exact three-key number/int literal with a pre-parse 20-character bound.
-- This closes ASCII, canonical sign/zero and int64 range locally. The
-- existing LowerAddLiteral parser has no pre-parse text bound/exact-key gate;
-- it is read-only and its unrelated arithmetic acceptance is unchanged.
intLiteral :: JVal -> Either String Integer
intLiteral value = do
  fields <- object "operand.lit" value
  unless (namesMatchSet ["l", "type", "value"] (map fst fields))
    (Left "int literal must have exactly l/type/value keys")
  tag <- text "l" fields
  rep <- text "type" fields
  unless (tag == "number" && rep == "int") (Left "literal is not number/int")
  digits <- text "value" fields
  unless (length (take 21 digits) <= 20) (Left "int literal text exceeds 20 characters")
  let (negative, magnitude) = case digits of
        '-' : rest -> (True, rest)
        _ -> (False, digits)
  unless (canonical magnitude && not (negative && magnitude == "0"))
    (Left "int literal is not canonical signed ASCII decimal")
  let absolute = decimalValue magnitude
      number = if negative then negate absolute else absolute
  unless (number >= -9223372036854775808 && number <= 9223372036854775807)
    (Left "int literal is outside signed int64 range")
  Right number
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False
    -- Total: explicit strict recursion over decimal digits (no bare 'foldl'').
    decimalValue :: String -> Integer
    decimalValue = go 0
      where
        go :: Integer -> String -> Integer
        go n [] = n
        go n (c : rest) =
          let n' = n * 10 + toInteger (ord c - ord '0')
          in n' `seq` go n' rest

-- The flag records whether this leaf is a literal, without changing operand
-- order or widening the full-identity formal-variable gate.
operand :: Ident -> JVal -> Either String ([Op], Bool)
operand onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- intLiteral literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or int lit"

-- | Pure source admission plus physical emission. Production arguments are
-- the sole w[0] input, with the result in w[0]; MethodRef carries no banks.
projectIntPredicateLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectIntPredicateLiteralPlan want method docHash sourceHash doc = do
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
  intRep "type_reps" rhs
  args <- items "args" rhs
  onlyFormal <- case args of
    [a] -> formal a
    _ -> Left "worker arity is not exactly one Int# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "predicate is not a primop")
  intRep "result_reps" body
  values <- items "args" body
  predicate <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand onlyFormal a
      (right, rightLiteral) <- operand onlyFormal b
      unless (leftLiteral /= rightLiteral) (Left "unary int-literal body requires exactly one formal var and one literal")
      predicateCode opName left right
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , predicate
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- Compare signed LONG values directly: subtraction would overflow at the
-- endpoints. Only comparison leaves/whole result arms are exchanged; the
-- source formal and literal identities and their positions are unchanged.
predicateCode :: String -> [Op] -> [Op] -> Either String [Op]
predicateCode name left right = case name of
  "<#" -> Right (emit (left ++ right) OIflt 1 0)
  "<=#" -> Right (emit (right ++ left) OIflt 0 1)
  ">#" -> Right (emit (right ++ left) OIflt 1 0)
  ">=#" -> Right (emit (left ++ right) OIflt 0 1)
  "==#" -> Right (emit (left ++ right) OIfeq 1 0)
  "/=#" -> Right (emit (left ++ right) OIfeq 0 1)
  _ -> Left ("operation is not a direct Int# predicate: " ++ name)
  where
    emit :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
    emit loads branch taken fall = assemblePlan
      [ loads
      , [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 4
        , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2]
        , OLdcLong taken, OLStore 4
        , OLabel "predicate_join" [0, 1, 2, 4]
        ]
      ]
