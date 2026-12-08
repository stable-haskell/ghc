-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native Int64# shift by a dynamic or small-literal Int# count,
-- frozen native-plan-v1.3 seam.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic validation,
-- bounded original input, established raw source/document hashes and existing
-- compiler-resolved MethodSpec; the fixed banks are value w[0] and count w[1]
-- with the single result in w[0]. MethodSpec cannot remap these banks. Hash
-- arguments are assertions, not independent input/freshness/semantic proof.
-- Qualified top[lifted], closed/reentrant, TWO ordinal locals: [int64] value
-- formal then [int] count formal, [int64] closure/op result. Mixed reps are
-- preserved, NEVER relabeled: an [int] value formal, an [int64] count formal,
-- or a non-[int64] result all refuse. Direct ORIGINAL uncheckedIShiftL64#/
-- uncheckedIShiftRA64#/uncheckedIShiftRL64# only (operator-verified pinned
-- primops rows 639-641, shape Int64# -> Int# -> Int64#); each op dispatches to
-- its exact physical shift and every other source op refuses. The value
-- operand is always the exact full-formal value var. The count operand is
-- either the exact full-formal count var (dynamic lane) or a canonical
-- number/int literal (literal lane). Literal values, swapped/iload-fed/
-- stored counts, general conversions, captures, cases and calls refuse.
-- No JSTG rewriting.
--
-- Pinned GHC range rule (sibling literal-lane contract): counts are
-- GHC-defined only inside 0..63. Literal counts outside 0..63 refuse here;
-- the projector never masks-and-accepts. Dynamic (var) counts carry no
-- literal to range-check; out-of-range dynamic counts are GHC-undefined and
-- carry no oracle result, and JVM low-6-bit masking stays an implementation
-- fact, never a compatibility claim.
--
-- Required provider (committed at author base): emitAdmissionV13, OL2I,
-- OLShl/OLShr/OLUShr, OLdcInt, planGateV13 and the shared typed validators'
-- adjacent lload/l2i/shift template rule. This module does not
-- implement/widen the shared checks. Dynamic lane: LONG,LONG->INT->LONG;
-- value w0->slot2, count w1->slot4, result slot6->w0, explicit RETURN2,
-- 23 ops. Literal lane: LONG,INT->LONG via existing OLdcInt; same banks,
-- slots and writeback, result slot6->w0, explicit RETURN2, 22 ops.
module Int64Shift
  (projectInt64ShiftPlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan, decimalValue) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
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

singleRep :: String -> String -> Fields -> Either String ()
singleRep expected name fields = do
  reps <- items name fields
  unless (reps == [JStr expected]) (Left (name ++ ": expected exactly [" ++ expected ++ "]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

-- Total strict decimal accumulator (explicit recursion replacing the old
-- qualified strict fold). Total on every finite input; callers gate 'digits'
-- to 1-2 ASCII digits first, so no out-of-contract input reaches arithmetic.
decimalValue :: String -> Integer
decimalValue = go 0
  where
    go :: Integer -> String -> Integer
    go acc [] = acc
    go acc (c : rest) =
      let acc' = acc * 10 + toInteger (ord c - ord '0')
      in acc' `seq` go acc' rest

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

formal :: String -> JVal -> Either String Ident
formal rep value = do
  fields <- object "formal" value
  singleRep rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Exact source order: the value operand must be the first formal var. A
-- literal value refuses: only the var/var and var/lit-count shapes admit.
formalValue :: Ident -> JVal -> Either String ()
formalValue onlyFormal value = do
  fields <- object "shift value" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "shift value.var" variable
      unless (ident == onlyFormal) (Left "shift value.var is not the exact formal identity")
    _ -> Left "shift value must contain exactly one formal var"

-- Dynamic count: the exact full-formal count var. Anything else (literal,
-- iload-fed, stored, converted) refuses here; the literal lane below is the
-- only literal shape.
formalCount :: Ident -> JVal -> Either String ()
formalCount onlyFormal value = do
  fields <- object "shift count" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "shift count.var" variable
      unless (ident == onlyFormal) (Left "shift count.var is not the exact formal identity")
    _ -> Left "shift count must contain exactly one formal var"

-- Closed exact literal shape and at most TWO ASCII digits before arithmetic.
-- Canonical 0..63 is the GHC-defined range on the 64-bit machine model; the
-- sibling literal lane's exact contract. Out-of-range counts refuse: the
-- projector never masks-and-accepts.
literalCount :: JVal -> Either String Integer
literalCount value = do
  fields <- object "shift count" value
  literal <- case fields of
    [("lit", node)] -> object "shift count.lit" node
    _ -> Left "shift count must contain exactly one literal"
  unless (namesMatchSet ["l", "type", "value"] (map fst literal))
    (Left "shift count literal must have exactly l/type/value keys")
  tag <- text "l" literal
  rep <- text "type" literal
  unless (tag == "number" && rep == "int") (Left "shift count is not number/int")
  digits <- text "value" literal
  unless (canonical digits)
    (Left "shift count is not canonical bounded ASCII decimal")
  let number = decimalValue digits
  unless (number <= 63) (Left "shift count is outside0..63")
  Right number
  where
    -- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
    -- Single pattern pass fusing the old @length <= 2@ + @all@
    -- traversals: at most two ASCII digits, no leading zero.
    canonical "0" = True
    canonical [first] = first >= '1' && first <= '9'
    canonical [first, second] =
      first >= '1' && first <= '9' && asciiDigit second
    canonical _ = False

-- | Pure source admission and explicit v1.3 physical emission. Production
-- arguments are w[0]/w[1] with the result in w[0]; MethodSpec cannot remap
-- these banks. The admitted worker is strictly two-formal ([int64] value,
-- [int] count); the count leaf selects the dynamic or literal lane.
projectInt64ShiftPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectInt64ShiftPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV13 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "Int64# shift argument banks must be exactly (0,1)")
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
  singleRep "int64" "type_reps" rhs
  args <- items "args" rhs
  (valueFormal, countFormal) <- case args of
    [value, count] -> do
      valueIdentified <- formal "int64" value
      countIdentified <- formal "int" count
      unless (valueIdentified /= countIdentified) (Left "worker has duplicate formal identities")
      Right (valueIdentified, countIdentified)
    _ -> Left "worker arity is not exactly two Int64#/Int# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "uncheckedIShiftL64#") -> Right OLShl
    ("primop", "uncheckedIShiftRA64#") -> Right OLShr
    ("primop", "uncheckedIShiftRL64#") -> Right OLUShr
    _ -> Left ("operation is not direct Int64# uncheckedIShiftL64#/RA64#/RL64#: " ++ opKind ++ " " ++ opName)
  singleRep "int64" "result_reps" body
  values <- items "args" body
  loads <- case values of
    [variable, counter] -> do
      formalValue valueFormal variable
      case counter of
        JObj [("var", _)] ->
          formalCount countFormal counter >> Right [OLLoad 2, OLLoad 4, OL2I]
        JObj [("lit", _)] -> do
          count <- literalCount counter
          Right [OLLoad 2, OLdcInt count]
        _ -> Left "shift count must contain exactly one formal var or literal"
    _ -> Left "shift operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , loads
        , [physical, OLStore 6]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
