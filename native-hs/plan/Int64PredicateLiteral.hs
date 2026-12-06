-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary signed Int64# predicate with exactly one literal, plan v1.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation, bounded original document/source, established hashes and the
-- compiler-recorded MethodRef. Hash arguments are assertions, not hashing
-- or semantic proof. Parent routing enforces unary bank0.
--
-- Select one qualified closed/reentrant top[lifted] closure with ONE
-- ordinal local [int64] formal, rhs.type_reps[int], result_reps[int],
-- and a direct ORIGINAL eqInt64#/geInt64#/gtInt64#/leInt64#/ltInt64# or
-- neInt64# operation. Exactly one leaf is the sole full-identity formal
-- variable and the other is a canonical signed ASCII int64 number literal;
-- either source position is kept. Both-var/both-literal/two-formal/case/
-- call/capture/foreign shapes refuse. Existing lcmp/iflt/ifeq/forward
-- labels produce LONG 0/1 without subtraction overflow. Slot2, w[0]
-- writeback and explicit RETURN2 preserve the ABI. Existing binary
-- Int64Predicate/Int-literal/other lanes stay unchanged. The original
-- fixture is a fresh-capture shape BET, not captured JSTG or a native oracle.
module Int64PredicateLiteral (projectInt64PredicateLiteralPlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import qualified LowerAddLiteral as Literal (checkLitInt64)
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel hiding (exactKeys)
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

exactKeys :: String -> [String] -> Fields -> Either String ()
exactKeys site names fields =
  unless (namesMatchSet names (map fst fields))
    (Left (site ++ ": unsupported or missing keys"))

int64Rep :: String -> Fields -> Either String ()
int64Rep name fields = do
  reps <- items name fields
  unless (reps == [JStr "int64"]) (Left (name ++ ": expected exactly [int64]"))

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

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old @length digits <= 20@ + @all@
-- sign/digit probe: counts valid characters, refusing early past 20
-- characters or on the first invalid character. Verdicts match the
-- old pair on every input, including empty and adversarial long texts.
int64TextBounds :: String -> Bool
int64TextBounds = go (0 :: Int)
  where
    go n [] = n <= 20
    go n (c : rest)
      | n >= 20 = False
      | c == '-' || asciiDigit c = let n' = n + 1 in n' `seq` go n' rest
      | otherwise = False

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
  int64Rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Int64# literals carry the int64 number tag; an int-typed literal refuses
-- (no rep relabeling). The canonical-text/range rules are rep-independent, so
-- after the int64 tag gate the frozen shared int64 parser decides acceptance
-- over a tag-substituted copy; the admitted shape keeps type int64.
int64Literal :: JVal -> Either String Integer
int64Literal value = do
  literalFields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] literalFields
  tag <- text "l" literalFields
  rep <- text "type" literalFields
  unless (tag == "number" && rep == "int64")
    (Left "operand.lit is not an int64 number literal")
  digits <- text "value" literalFields
  -- Bound parsing before the shared canonical-int64 gate. A signed
  -- int64 takes at most 20 characters; all decimal digits are ASCII.
  unless (int64TextBounds digits)
    (Left "operand.lit.value exceeds canonical int64 text bounds")
  Literal.checkLitInt64
    (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])])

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
      number <- int64Literal literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or int64 lit"

-- | Pure source admission plus physical emission. Production arguments are
-- the sole w[0] input, with the result in w[0]; MethodRef carries no banks.
projectInt64PredicateLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectInt64PredicateLiteralPlan want method docHash sourceHash doc = do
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
  -- closure type_reps denotes the closure's result type, not its arguments.
  intRep "type_reps" rhs
  args <- items "args" rhs
  onlyFormal <- case args of
    [a] -> formal a
    _ -> Left "worker arity is not exactly one Int64# formal"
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
      unless (leftLiteral /= rightLiteral) (Left "unary int64-literal body requires exactly one formal var and one literal")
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
  "ltInt64#" -> Right (emit (left ++ right) OIflt 1 0)
  "leInt64#" -> Right (emit (right ++ left) OIflt 0 1)
  "gtInt64#" -> Right (emit (right ++ left) OIflt 1 0)
  "geInt64#" -> Right (emit (left ++ right) OIflt 0 1)
  "eqInt64#" -> Right (emit (left ++ right) OIfeq 1 0)
  "neInt64#" -> Right (emit (left ++ right) OIfeq 0 1)
  _ -> Left ("operation is not a direct Int64# predicate: " ++ name)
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
