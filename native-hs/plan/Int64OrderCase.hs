-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native signed Int64# order-case: case over ltInt64#/leInt64#/gtInt64#/geInt64#.
--
-- Caller prerequisites: full pinned canonical/schema/header/semantic document
-- validation, strict UTF-8 and input caps. Hashes are unchanged caller-provider
-- assertions, not cryptographic or semantic proofs. This is not a validator.
--
-- Exact closed reentrant top[lifted] two-Int64# worker whose body is ONE case on
-- a direct signed comparison primop over the two formals (result_reps [int],
-- primitive-int case binder, alt_type prim int, exactly one 1# arm and the
-- DEFAULT arm in either order) with two direct Int64# arithmetic tails
-- (plusInt64#/subInt64#/timesInt64# over formal vars or canonical int64
-- literals, result int64). The worker result is a single Int64# (type_reps
-- [int64]). The Int# case binder is never an Int64# operand: any binder use
-- outside the case header refuses, and no rep is ever relabeled.
--
-- Order normalization mirrors the unsigned sibling: LE(x,y) T/E becomes
-- LT(y,x) E/T and GE(x,y) T/E becomes LT(x,y) E/T; the single emitted
-- spine is plain lcmp + iflt with the taken arm at l_then. Comparison is
-- SIGNED, so no bias is applied: unlike the unsigned lane, both condition
-- words load directly. Equality primops (eqInt64#/neInt64#) are deliberately
-- NOT admitted: this family is the signed order-case projector only.
-- Unsupported shapes refuse without emission. The actual envelope must be
-- demonstrated by fresh capture before admission is claimed; fixture capture
-- is UNRUN.
--
-- Slots/banks/RETURN reuse the existing predicate/arithmetic pattern
-- (w[0]/w[1] in, w[0] out, explicit Abi RETURN 2); no new carrier, op,
-- bank, or shared-op change. MethodSpec cannot remap banks.
module Int64OrderCase (projectInt64OrderCasePlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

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

expectReps :: String -> String -> Fields -> Either String ()
expectReps expected name fields = do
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
  expectReps "int64" "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- The comparison case binder is primitive Int#, never Int64#: a local
-- ordinal-bearing identity with [int] reps, fresh against both formals.
caseBinder :: JVal -> Either String Ident
caseBinder value = do
  fields <- object "case.binder" value
  expectReps "int" "reps" fields
  ident <- field "id" fields >>= valueIdent "case.binder.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "case.binder.id is not an ordinal-bearing local identity")
  Right ident

-- Int64# literals carry the int64 number tag; an int-typed literal refuses
-- (no rep relabeling). The canonical-text/range rules are rep-independent, so
-- after the int64 tag gate the frozen shared int64 parser decides acceptance
-- over a tag-substituted copy; the admitted shape keeps type int64.
int64Literal :: JVal -> Either String Integer
int64Literal value = do
  fields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] fields
  tag <- text "l" fields
  rep <- text "type" fields
  unless (tag == "number" && rep == "int64")
    (Left "operand.lit is not an int64 number literal")
  digits <- text "value" fields
  -- Bound parsing before the shared canonical-int64 gate. A signed
  -- int64 takes at most 20 characters; all decimal digits are ASCII.
  unless (int64TextBounds digits)
    (Left "operand.lit.value exceeds canonical int64 text bounds")
  Literal.checkLitInt64
    (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])])

-- Each scrutinee operand is a formal leaf. In particular a same-short-name
-- reference with an added/dropped/changed unit, module, entity, namespace
-- or ordinal refuses, and Int64# literals refuse here: the comparison reads
-- the two formals, in either order, possibly twice.
scrutOperand :: (Ident, Ident) -> JVal -> Either String [Op]
scrutOperand (first, second) value = do
  fields <- object "scrutinee operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "scrutinee operand.var" variable
      if ident == first then Right [OLLoad 2]
        else if ident == second then Right [OLLoad 4]
        else Left "scrutinee operand is not either exact formal identity"
    _ -> Left "scrutinee operand must contain exactly one formal var"

-- Project the comparison scrutinee to condition loads in lcmp order
-- plus whether the source 1# arm is the branch-taken arm. LE(x,y) T/E
-- becomes LT(y,x) E/T and GE(x,y) T/E becomes LT(x,y) E/T, so emission is
-- always a single lcmp + iflt spine. Equality primops are not order and
-- refuse; non-primop and non-comparison ops refuse.
scrutinee :: (Ident, Ident) -> JVal -> Either String ([Op], [Op], Bool)
scrutinee formals value = do
  fields <- object "rhs.body.scrut" value
  tag <- text "e" fields
  unless (tag == "op") (Left ("scrutinee is not an op: " ++ tag))
  operation <- field "op" fields >>= object "rhs.body.scrut.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  (swap, takenThen) <- case (opKind, opName) of
    ("primop", "ltInt64#") -> Right (False, True)
    ("primop", "gtInt64#") -> Right (True, True)
    ("primop", "leInt64#") -> Right (True, False)
    ("primop", "geInt64#") -> Right (False, False)
    _ -> Left ("scrutinee is not an admitted signed order primop: " ++ opKind ++ " " ++ opName)
  values <- items "args" fields
  (left, right) <- case values of
    [a, b] -> do
      l <- scrutOperand formals a
      r <- scrutOperand formals b
      Right (l, r)
    _ -> Left "scrutinee arity is not two"
  expectReps "int" "result_reps" fields
  if swap then Right (right, left, takenThen) else Right (left, right, takenThen)

-- Split the alternative list into the 1# (THEN) and __DEFAULT__ (ELSE)
-- right-hand sides. Exactly one of each is required, in either order.
splitAlts :: [JVal] -> Either String (JVal, JVal)
splitAlts alts = do
  tagged <- mapM tagAlt alts
  let thens = [rhs | (isThen, rhs) <- tagged, isThen]
      elses = [rhs | (isThen, rhs) <- tagged, not isThen]
  case (thens, elses) of
    ([thenRhs], [elseRhs]) -> Right (thenRhs, elseRhs)
    _ -> Left "case alts are not exactly one 1# arm and the DEFAULT arm"

-- Tag one alternative: True for the int 1# literal arm, False for
-- __DEFAULT__. Data-constructor, int64-typed, and other literal tags refuse.
tagAlt :: JVal -> Either String (Bool, JVal)
tagAlt value = do
  fields <- object "rhs.body.alts[]" value
  conValue <- field "con" fields
  conFields <- object "rhs.body.alts[].con" conValue
  conTag <- text "c" conFields
  binders <- items "binders" fields
  unless (null binders) (Left "alt binds variables: not admitted")
  rhsValue <- field "rhs" fields
  case conTag of
    "lit" -> do
      litValue <- field "lit" conFields
      litFields <- object "rhs.body.alts[].con.lit" litValue
      ltag <- text "l" litFields
      ltype <- text "type" litFields
      lvalue <- text "value" litFields
      if ltag == "number" && ltype == "int" && lvalue == "1"
        then Right (True, rhsValue)
        else Left ("alt tag is not int literal 1: " ++ ltag ++ "/" ++ ltype ++ "/" ++ lvalue)
    "default" -> Right (False, rhsValue)
    _ -> Left ("alt con is not lit/default: " ++ conTag)

-- Project one direct Int64# arithmetic tail: plusInt64#/subInt64#/timesInt64#
-- over two leaves, each an exact formal or a canonical int64 literal, with
-- an int64 result. The Int# case binder is refused as an operand here, never
-- coerced. Bare variables, bare literals, calls, cases, lets, ticks, and
-- any other arm shape refuse: tails are direct only.
armCode :: (Ident, Ident) -> Ident -> JVal -> Either String [Op]
armCode (first, second) binder value = do
  fields <- object "arm" value
  tag <- text "e" fields
  unless (tag == "op") (Left ("arm is not a direct op: " ++ tag))
  operation <- field "op" fields >>= object "arm.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusInt64#") -> Right OLAdd
    ("primop", "subInt64#") -> Right OLSub
    ("primop", "timesInt64#") -> Right OLMul
    _ -> Left ("arm op is not plusInt64#/subInt64#/timesInt64#: " ++ opKind ++ " " ++ opName)
  expectReps "int64" "result_reps" fields
  values <- items "args" fields
  loads <- case values of
    [a, b] -> (++) <$> armLeaf a <*> armLeaf b
    _ -> Left "arm arity is not two"
  Right (loads ++ [physical, OLStore 6])
  where
    armLeaf leaf = do
      leafFields <- object "arm operand" leaf
      case leafFields of
        [("var", variable)] -> do
          ident <- valueIdent "arm operand.var" variable
          if ident == binder
            then Left "arm operand uses the Int# case binder as an Int64# operand"
            else if ident == first then Right [OLLoad 2]
            else if ident == second then Right [OLLoad 4]
            else Left "arm operand is not either exact formal identity"
        [("lit", literal)] -> do
          number <- int64Literal literal
          Right [OLdcLong number]
        _ -> Left "arm operand must contain exactly one formal var or int64 lit"

-- | Pure source admission plus physical emission. Production arguments are
-- w[0]/w[1], with the result in w[0]; MethodSpec cannot remap these banks.
projectInt64OrderCasePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectInt64OrderCasePlan want method docHash sourceHash doc = do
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
  expectReps "int64" "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- formal a
      second <- formal b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Int64# formals"
  body <- field "body" rhs >>= object "rhs.body"
  bodyTag <- text "e" body
  unless (bodyTag == "case") (Left ("worker body is not a comparison case: " ++ bodyTag))
  scrutValue <- field "scrut" body
  (condFirst, condSecond, takenThen) <- scrutinee formals scrutValue
  binderValue <- field "binder" body
  caseId <- caseBinder binderValue
  unless (caseId /= fst formals && caseId /= snd formals)
    (Left "case binder duplicates a formal")
  altType <- field "alt_type" body >>= object "rhs.body.alt_type"
  altT <- text "t" altType
  altRep <- text "rep" altType
  unless (altT == "prim" && altRep == "int") (Left "case alt_type is not prim Int#")
  altValues <- items "alts" body
  (thenRhs, elseRhs) <- splitAlts altValues
  thenOps <- armCode formals caseId thenRhs
  elseOps <- armCode formals caseId elseRhs
  let (takenOps, fallOps) = if takenThen then (thenOps, elseOps) else (elseOps, thenOps)
      readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , condFirst
        , condSecond
        , [OLCmp, OIflt "l_then"]
        , fallOps
        , [OGoto "l_join", OLabel "l_then" [0, 1, 2, 4]]
        , takenOps
        , [OLabel "l_join" [0, 1, 2, 4, 6]]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
