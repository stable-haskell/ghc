-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission and whole-method lowering of direct Int64# predicates.
--
-- Caller prerequisites: the pinned JSTG document has passed canonical JSON,
-- schema/header/semantic validation and input resource bounds. This is a
-- worker gate, not another document validator. Hashes are caller-provider
-- assertions over the actual document/source bytes, not semantic proofs.
-- MethodSpec supplies the existing compiler-resolved owner/entry label; the
-- unchanged Java bridge still checks that actual emission target exactly.
--
-- Select exactly one qualified top-level closed, reentrant two-Int64# worker.
-- Its body must be a direct signed Int64# comparison returning 0/1, with
-- operands that are the exact formals or canonical Int64# literals. No calls,
-- cases, lets, captures or arithmetic bodies are admitted. Haskell spells the
-- complete physical method, including slots, Fiber.w transfers and Abi.RETURN
-- (=2). No Java allocator, runtime invocation, reference-bank mutation or
-- safepoint is introduced. The bounded forward-only block returns through the
-- existing explicit-stack ABI. The unchanged PlanModel validator checks every
-- plan.
--
-- Operator pin: pinned primops.txt.pp rows 646-651 declare
-- eqInt64#/geInt64#/gtInt64#/leInt64#/ltInt64#/neInt64#
-- (Int64# -> Int64# -> Int#). Formals carry the int64 rep; the closure
-- carries the int rep (StgRhsClosure result, not formals). The comparison
-- result carries the int rep (comparisons RETURN Int#, never
-- relabeled). SIGNED comparison reuses the existing lcmp + branch ops, the
-- same pattern as the direct Int# predicate lane. Both reps share the
-- established 64-bit bank discipline (long locals, Fiber.w:[J), so the
-- physical block matches that lane.
module Int64Predicate (projectInt64PredicatePlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import qualified LowerAddLiteral as Literal (checkLitInt64)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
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

-- Each operand is a leaf. In particular a same-short-name reference with
-- an added/dropped/changed unit, module, entity, namespace or ordinal refuses.
-- Int64# literals carry the int64 number tag; an int-typed literal refuses
-- (no rep relabeling). The canonical-text/range rules are rep-independent, so
-- after the int64 tag gate the frozen shared int64 parser decides acceptance
-- over a tag-substituted copy; the admitted shape keeps type int64.
operand :: (Ident, Ident) -> JVal -> Either String [Op]
operand (first, second) value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == first then Right [OLLoad 2]
        else if ident == second then Right [OLLoad 4]
        else Left "operand.var is not either exact formal identity"
    [("lit", literal)] -> do
      literalFields <- object "operand.lit" literal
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
      number <- Literal.checkLitInt64
        (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])])
      Right [OLdcLong number]
    _ -> Left "operand must contain exactly one var or lit"

-- | Pure source admission plus physical emission. Production arguments are
-- w[0]/w[1], with the result in w[0]; MethodSpec cannot remap these banks.
projectInt64PredicatePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectInt64PredicatePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Int64# argument banks must be exactly (0,1)")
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
  formals <- case args of
    [a, b] -> do
      first <- formal a
      second <- formal b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Int64# formals"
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
      left <- operand formals a
      right <- operand formals b
      predicateCode opName left right
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , predicate
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- Normalize the SOURCE predicate, never the document: LT/GT take the
-- less-than arm, LE/GE take its complement, EQ/NE use equality/complement.
-- Swap operands for GT/LE rather than subtracting (which would overflow).
-- Result arms contain LONG 0/1, since Int# occupies a Fiber word lane.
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
      , [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
        , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
        , OLdcLong taken, OLStore 6
        , OLabel "predicate_join" [0, 1, 2, 4, 6]
        ]
      ]
