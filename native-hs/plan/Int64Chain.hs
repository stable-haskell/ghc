-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission and whole-method lowering of one strict Int64# chain.
--
-- Caller prerequisites: the pinned JSTG document has passed canonical JSON,
-- schema/header/semantic validation and input resource bounds. This is a
-- worker gate, not another document validator. Hashes are caller-provider
-- assertions over the actual document/source bytes, not semantic proofs.
-- MethodSpec supplies the existing compiler-resolved owner/entry label; the
-- unchanged Java bridge still checks that actual emission target exactly.
--
-- Select exactly one qualified top-level closed, reentrant two-Int64# worker.
-- Its body is ONE primitive-Int64# DEFAULT case: an arithmetic scrutinee, one
-- fresh local case binder, no alternative binders, and a direct arithmetic
-- tail. Both operations are plusInt64#, subInt64# or timesInt64#. The case
-- binder is not in scope in the scrutinee. Haskell emits the strict
-- intermediate store before the tail, all physical slots and Fiber.w
-- transfers, and Abi.RETURN (=2). No calls, additional cases, lets,
-- captures, reference-bank mutations or safepoints are introduced. PlanModel
-- validates the complete bounded method.
--
-- Operator pin: pinned primops.txt.pp rows 619/623/625 declare
-- plusInt64#/subInt64#/timesInt64# (Int64# -> Int64# -> Int64#). Int64 and Int
-- stay distinct source reps: an [int] formal or [int] result refuses, and an
-- [int]-typed literal refuses; only the [int64] number literal is admitted.
-- Both reps share the established 64-bit bank discipline (long locals,
-- Fiber.w:[J), so the physical block matches the direct Int# arithmetic lane.
module Int64Chain (projectChainInt64Plan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan, Environment, slotEnvFrom, slotEnvLookup, slotEnvInsert, slotEnvMember) where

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

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
type Environment = Map.Map String Int

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
slotEnvFrom :: [(Ident, Int)] -> Environment
slotEnvFrom pairs = Map.fromList [(show ident, slot) | (ident, slot) <- pairs]

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
slotEnvLookup :: Ident -> Environment -> Maybe Int
slotEnvLookup ident env = Map.lookup (show ident) env

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
slotEnvInsert :: Ident -> Int -> Environment -> Environment
slotEnvInsert ident slot env = Map.insert (show ident) slot env

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
slotEnvMember :: Ident -> Environment -> Bool
slotEnvMember ident env = Map.member (show ident) env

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

localBinder :: String -> JVal -> Either String Ident
localBinder site value = do
  fields <- object site value
  int64Rep "reps" fields
  ident <- field "id" fields >>= valueIdent (site ++ ".id")
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left (site ++ ".id is not an ordinal-bearing local identity"))
  Right ident

-- Each operand is a leaf. In particular a same-short-name reference with
-- an added/dropped/changed unit, module, entity, namespace or ordinal refuses.
-- Int64# literals carry the int64 number tag; an int-typed literal refuses
-- (no rep relabeling). The canonical-text/range rules are rep-independent, so
-- after the int64 tag gate the frozen shared int64 parser decides acceptance
-- over a tag-substituted copy; the admitted shape keeps type int64.
operand :: Environment -> JVal -> Either String [Op]
operand environment value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      case slotEnvLookup ident environment of
        Just slot -> Right [OLLoad slot]
        Nothing -> Left "operand.var is not an exact in-scope identity"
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
projectChainInt64Plan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectChainInt64Plan want method docHash sourceHash doc = do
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
  int64Rep "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- localBinder "formal" a
      second <- localBinder "formal" b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Int64# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "case") (Left ("worker body is not the one strict case: " ++ tag))
  let environment = slotEnvFrom [(fst formals, 2), (snd formals, 4)]
  scrutinee <- field "scrut" body >>= arithmetic environment
  caseBinder <- field "binder" body >>= localBinder "case binder"
  unless (caseBinder /= fst formals && caseBinder /= snd formals)
    (Left "case binder is not fresh relative to the formals")
  altType <- field "alt_type" body >>= object "case alt_type"
  altTag <- text "t" altType
  altRep <- text "rep" altType
  unless (altTag == "prim" && altRep == "int64")
    (Left "case alt_type is not primitive int64")
  alternatives <- items "alts" body
  tailValue <- case alternatives of
    [only] -> do
      alternative <- object "case alternative" only
      constructor <- field "con" alternative >>= object "case alternative.con"
      exactKeys "case alternative.con" ["c"] constructor
      conTag <- text "c" constructor
      unless (conTag == "default") (Left "case alternative is not DEFAULT")
      binders <- items "binders" alternative
      unless (null binders) (Left "DEFAULT alternative binds variables")
      field "rhs" alternative
    _ -> Left "case must have exactly one DEFAULT alternative"
  -- Deliberately expose the fresh binder ONLY to the tail. The emitted
  -- lstore6 below also precedes every possible tail load of that binding.
  tailCode <- arithmetic (slotEnvInsert caseBinder 6 environment) tailValue
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , scrutinee
        , [OLStore 6]
        , tailCode
        , [OLStore 8]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 8, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong, SlotDecl 8 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- Each source operation leaves exactly one long on the JVM operand stack.
-- No substitution duplicates or reorders the strict intermediate computation.
arithmetic :: Environment -> JVal -> Either String [Op]
arithmetic environment value = do
  body <- object "arithmetic operation" value
  tag <- text "e" body
  unless (tag == "op") (Left ("arithmetic body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "arithmetic operation.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusInt64#") -> Right OLAdd
    ("primop", "subInt64#") -> Right OLSub
    ("primop", "timesInt64#") -> Right OLMul
    _ -> Left ("operation is not Int64# plusInt64#/subInt64#/timesInt64#: " ++ opKind ++ " " ++ opName)
  int64Rep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> (++) <$> operand environment a <*> operand environment b
    _ -> Left "binary operation arity is not two"
  Right (loads ++ [physical])
