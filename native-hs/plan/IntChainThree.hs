-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission and physical lowering of exactly two strict Int# cases.
--
-- Caller prerequisites: full pinned JSTG canonical/schema/header/semantic
-- validation and input resource bounds. Document/source hashes are caller
-- assertions over actual bytes, not proofs. The MethodSpec owner/entry label
-- is compiler-resolved and checked by the unchanged Java bridge.
--
-- Select one qualified, closed, reentrant two-Int# closure. Its original body
-- must be case(op)/case(op)/op: two primitive-int single-DEFAULT cases with
-- no alternative binders, then a direct arithmetic tail. All three ORIGINAL
-- ops are +#/-#/*# with exact scoped variables or canonical int64 literals.
-- A case binder enters scope only after its scrutinee, and must be a fresh
-- complete ordinal-bearing identity. Ordinals are per name, not globally unique.
--
-- Banks are exactly (0,1), result w[0]. Long slots 2/4 hold formals, 6/8 the
-- strict intermediates and 10 the result. Thirty instructions, twelve occupied
-- slot units including reserved 0/1, one label, no calls or safepoints; all fit
-- the existing PlanModel limits. No IR/ABI/receipt or previous-family change.
-- SHAPE BET 2CASE-3OP: fresh capture must retain the exact nested shape;
-- synthetic checks are not a substitute for native/JAR qualification.
module IntChainThree (projectChainThreePlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan, slotEnvFrom, slotEnvLookup, slotEnvInsert, slotEnvMember) where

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
type Environment = Map.Map String Int  -- See Note [B3 Plan Int Arith Perf] in IntArithmetic.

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

exactKeys :: String -> [String] -> Fields -> Either String ()
exactKeys site names fields =
  unless (namesMatchSet names (map fst fields))
    (Left (site ++ ": unsupported or missing keys"))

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

-- Close the shallow Gate reader before full six-field Eq (ns=v has no parent).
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
  intRep "reps" fields
  ident <- field "id" fields >>= valueIdent (site ++ ".id")
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left (site ++ ".id is not an ordinal-bearing local identity"))
  Right ident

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
      digits <- text "value" literalFields
      unless (int64TextBounds digits)
        (Left "operand.lit.value exceeds canonical int64 text bounds")
      number <- Literal.checkLitInt64 value
      Right [OLdcLong number]
    _ -> Left "operand must contain exactly one var or lit"

arithmetic :: Environment -> JVal -> Either String [Op]
arithmetic environment value = do
  body <- object "arithmetic operation" value
  tag <- text "e" body
  unless (tag == "op") (Left ("arithmetic body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "arithmetic operation.op"
  kind <- text "k" operation
  name <- text "name" operation
  physical <- case (kind, name) of
    ("primop", "+#") -> Right OLAdd
    ("primop", "-#") -> Right OLSub
    ("primop", "*#") -> Right OLMul
    _ -> Left ("operation is not Int# +#/-#/*#: " ++ kind ++ " " ++ name)
  intRep "result_reps" body
  args <- items "args" body
  loads <- case args of
    [a, b] -> (++) <$> operand environment a <*> operand environment b
    _ -> Left "binary operation arity is not two"
  Right (loads ++ [physical])

-- Inspect ONE case, without extending the scrutinee's environment. This
-- helper does not recurse: the public gate calls it exactly twice.
strictCase :: String -> Environment -> JVal -> Either String ([Op], Ident, JVal)
strictCase site environment value = do
  body <- object site value
  tag <- text "e" body
  unless (tag == "case") (Left (site ++ ": expected strict case"))
  scrutinee <- field "scrut" body >>= arithmetic environment
  binder <- field "binder" body >>= localBinder (site ++ ".binder")
  unless (not (slotEnvMember binder environment)) (Left (site ++ ": case binder is not fresh"))
  altType <- field "alt_type" body >>= object (site ++ ".alt_type")
  altTag <- text "t" altType
  altRep <- text "rep" altType
  unless (altTag == "prim" && altRep == "int") (Left (site ++ ": alt_type is not primitive int"))
  alternatives <- items "alts" body
  tailValue <- case alternatives of
    [only] -> do
      alternative <- object (site ++ ".alternative") only
      constructor <- field "con" alternative >>= object (site ++ ".alternative.con")
      exactKeys "DEFAULT constructor" ["c"] constructor
      conTag <- text "c" constructor
      unless (conTag == "default") (Left (site ++ ": alternative is not DEFAULT"))
      binders <- items "binders" alternative
      unless (null binders) (Left (site ++ ": DEFAULT binds variables"))
      field "rhs" alternative
    _ -> Left (site ++ ": expected exactly one DEFAULT alternative")
  Right (scrutinee, binder, tailValue)

projectChainThreePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectChainThreePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Int# argument banks must be exactly (0,1)")
  case msName method of
    'b' : digits | not (null digits) && all asciiDigit digits -> Right ()
    _ -> Left "method name is not b<label>"
  _ <- object "document" doc
  entry <- selectTopWorker (wwUnit want) (wwModule want) (wwName want) (wwNs want) doc
  entryFields <- object "binding" entry
  binder <- field "binder" entryFields >>= object "binding.binder"
  ident <- field "id" binder >>= valueIdent "binding.binder.id"
  unless (identUnit ident == Just (wwUnit want) && identModule ident == Just (wwModule want)
      && identName ident == Just (wwName want) && identNs ident == Just (wwNs want))
    (Left "binding full qualified identity differs")
  reps <- items "reps" binder
  unless (reps == [JStr "lifted"]) (Left "top-level closure binder reps must be [lifted]")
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
      first <- localBinder "formal" a
      second <- localBinder "formal" b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (slotEnvFrom [(first, 2), (second, 4)])
    _ -> Left "worker arity is not exactly two Int# formals"
  (outerCode, outer, innerValue) <- field "body" rhs >>= strictCase "outer case" formals
  let outerScope = slotEnvInsert outer 6 formals
  (innerCode, inner, tailValue) <- strictCase "inner case" outerScope innerValue
  tailCode <- arithmetic (slotEnvInsert inner 8 outerScope) tailValue
  let readBank index target = [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , outerCode
        , [OLStore 6]
        , innerCode
        , [OLStore 8]
        , tailCode
        , [OLStore 10]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 10, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong,
          SlotDecl 8 2 TyLong, SlotDecl 10 2 TyLong] code admission
  validatePlan plan
  Right plan
