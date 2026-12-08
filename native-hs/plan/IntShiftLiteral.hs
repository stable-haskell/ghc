-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native Int# shift by a literal count, frozen native-plan-v1.2 seam.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic validation,
-- bounded original input, established raw source/document hashes and exact
-- compiler-recorded MethodRef; parent routing enforces unary bank0. Hash
-- arguments are assertions, not independent input/freshness/semantic proof.
-- Qualified top[lifted], closed/reentrant, ONE ordinal local [int] formal,
-- [int] closure/op result. Direct ORIGINAL uncheckedIShiftL#/RA#/RL# only;
-- EXACT operand order is sole full-formal var then number/int literal0..63.
-- Word/narrow/Int64 reps, variable/swapped counts, captures/cases/calls refuse.
-- Count0 may optimize away during fresh capture: unit admission is not proof
-- that a source fixture retained an original primop. No JSTG rewriting.
--
-- Pinned GHC2c2ebfa8 primops.txt.pp865--873: outside0..wordsize-1 is undefined.
-- The source gate never adopts JVM masked-count behavior for those values.
-- Actual pinned boot doc77f70e9338d3c56c19da911b75784e619a0d66fd90715d4ea9098fe21d4887cf:
-- ghc-internal/GHC.Internal.Bignum.WordArray/wordsToBytes# and bytesToWords#
-- have this envelope with i ord0[int], original left/logical-right shifts
-- and number/int count3; WordArray.hs33--38 agrees. Fresh fixture remains BET.
--
-- Required provider (not present at author base4a1eb875): emitAdmissionV12,
-- OLShl/OLShr/OLUShr, planGateV12 and both shared typed validators' adjacent
-- OLdcInt0..63 rule. This module does not implement/widen the shared checks.
-- Stack LONG,INT->LONG; count uses existing OLdcInt (no OL2I/carrier). Sole
-- inputw0->slot2, resultslot4->w0, explicit RETURN2,17ops, existing caps.
module IntShiftLiteral (projectIntShiftLiteralPlan, hasNoDupsOn, namesMatchSet, identityFieldSet, assemblePlan) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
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

-- Exact source order and full identifier, independent of the count leaf.
formalVariable :: Ident -> JVal -> Either String ()
formalVariable onlyFormal value = do
  fields <- object "shift value" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "shift value.var" variable
      unless (ident == onlyFormal) (Left "shift value.var is not the sole exact formal identity")
    _ -> Left "shift value must contain exactly one formal var"

-- Closed exact literal shape and at most TWO ASCII digits before arithmetic.
-- Canonical0..63 is the GHC-defined range on the bound64bit machine model.
shiftCount :: JVal -> Either String Integer
shiftCount value = do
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
    -- Total: explicit strict recursion over decimal digits (no bare 'foldl'').
    decimalValue :: String -> Integer
    decimalValue = go 0
      where
        go :: Integer -> String -> Integer
        go n [] = n
        go n (c : rest) =
          let n' = n * 10 + toInteger (ord c - ord '0')
          in n' `seq` go n' rest

-- | Pure source admission and explicit v1.2 physical emission. MethodRef
-- carries no bank mapping; the sole argument and result both occupy w[0].
projectIntShiftLiteralPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectIntShiftLiteralPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV12 worker docHash sourceHash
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
  physical <- case (opKind, opName) of
    ("primop", "uncheckedIShiftL#") -> Right OLShl
    ("primop", "uncheckedIShiftRA#") -> Right OLShr
    ("primop", "uncheckedIShiftRL#") -> Right OLUShr
    _ -> Left ("operation is not direct Int# uncheckedIShiftL#/RA#/RL#: " ++ opKind ++ " " ++ opName)
  intRep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [variable, literal] -> do
      formalVariable onlyFormal variable
      count <- shiftCount literal
      Right [OLLoad 2, OLdcInt count]
    _ -> Left "shift operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemblePlan
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , loads
        , [physical, OLStore 4]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
