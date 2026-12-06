-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native direct Char# comparison, returning primitive Int# 0/1.
--
-- Caller prerequisites: full pinned canonical/schema/header/semantic
-- validation and bounded inputs, raw-byte source/document hashes from the
-- established provider, and the actual compiler-resolved MethodSpec target.
-- This is a worker projector, not a document validator or hashing provider.
--
-- Exact closed reentrant top[lifted] two-word worker, direct original
-- gtChar#/geChar#/eqChar#/neChar#/ltChar#/leChar#, int closure/result
-- annotations, formal var leaves only. Char# formals use the JSTG scalar
-- "word" rep (there is no "char" rep); the Int# result uses "int".
-- Literals, casts, calls and cases refuse. The actual envelope must be
-- demonstrated by fresh capture before admission is claimed.
--
-- Java CharFamily orders lt/le/gt/ge UNSIGNED (eq/ne are sign-agnostic),
-- and Char values are non-negative code points, so biased signed lcmp
-- agrees with unsigned order on this lane; eq/ne compare the raw lanes.
-- Bias BOTH ordered operands by wrapped addition of -2^63 before signed
-- lcmp. Then invert/swap the existing less-than branch as required.
-- Slots/bank/RETURN and explicit stack stay the existing predicate pattern;
-- no invokes, safepoints or new IR. v1/v1.1 ops only.
module CharPredicate (projectCharPredicatePlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | noDupKeys fields = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

-- | Duplicate-key probe in one strict pass over the pairs: no @map fst@
-- intermediate and no second @length@ traversal
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
noDupKeys :: Fields -> Bool
noDupKeys = go Set.empty
  where
    go _ [] = True
    go seen ((key, _) : rest)
      | key `Set.member` seen = False
      | otherwise = let seen' = Set.insert key seen in seen' `seq` go seen' rest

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
rep expected name fields = do
  reps <- items name fields
  unless (reps == [JStr expected]) (Left (name ++ ": expected exactly [" ++ expected ++ "]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

canonicalOrd :: String -> Bool
-- | Canonical bounded-int32 spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalOrd "0" = True
canonicalOrd digits@(first : rest)
  | first < '1' || first > '9' = False
  | otherwise = go 1 rest
  where
    go :: Int -> String -> Bool
    go count [] = count <= 10 && (count < 10 || digits <= "2147483647")
    go count (c : cs)
      | not (asciiDigit c) = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) cs
canonicalOrd [] = False

-- Gate.readIdent carries all six fields, but deliberately accepts shallow
-- shapes. Close the value-identity shape here before using its full Eq.
-- | Closed identity attribute names: one 'Set' membership probe per key
-- instead of a per-key @(==)@ chain over a rebuilt list
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
identityKeys :: Set.Set String
identityKeys = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

-- | Single-pass identity cell extraction: one traversal collects the
-- closed-key verdict plus every cell the validators below read, replacing
-- the six former linear scans (three 'text' reads, three 'lookup' probes).
-- Validation order and every diagnostic match the old scans exactly: keys
-- are unique after 'object', so first-wins equals the old 'lookup'
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
collectIdentCells
  :: Fields
  -> (Bool, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal, Maybe JVal)
collectIdentCells = go False Nothing Nothing Nothing Nothing Nothing Nothing
  where
    go bad entity name ns ord unit modul [] = (bad, entity, name, ns, ord, unit, modul)
    go bad entity name ns ord unit modul ((key, val) : rest) =
      let bad' = bad || key `Set.notMember` identityKeys
      in case key of
        "entity" -> go bad' (Just val) name ns ord unit modul rest
        "name" -> go bad' entity (Just val) ns ord unit modul rest
        "ns" -> go bad' entity name (Just val) ord unit modul rest
        "ord" -> go bad' entity name ns (Just val) unit modul rest
        "unit" -> go bad' entity name ns ord (Just val) modul rest
        "module" -> go bad' entity name ns ord unit (Just val) rest
        _ -> go bad' entity name ns ord unit modul rest

-- | Read one collected cell with the old 'text' diagnostics: a missing
-- cell reports the missing field, a non-string cell its expected shape.
cellText :: String -> Maybe JVal -> Either String String
cellText name Nothing = Left ("missing field: " ++ name)
cellText _ (Just (JStr s)) = Right s
cellText name _ = Left (name ++ ": expected string")

valueIdent :: String -> JVal -> Either String Ident
valueIdent site value = do
  fields <- object site value
  let (unknownKey, entityCell, nameCell, nsCell, ordCell, unitCell, moduleCell) =
        collectIdentCells fields
  unless (not unknownKey) (Left (site ++ ": unsupported identity field"))
  entity <- cellText "entity" entityCell
  name <- cellText "name" nameCell
  namespace <- cellText "ns" nsCell
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case ordCell of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (unitCell, moduleCell) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  rep "word" "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Each operand is a leaf. In particular a same-short-name reference with
-- an added/dropped/changed unit, module, entity, namespace or ordinal refuses.
operand :: (Ident, Ident) -> JVal -> Either String [Op]
operand (first, second) value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == first then Right [OLLoad 2]
        else if ident == second then Right [OLLoad 4]
        else Left "operand.var is not either exact formal identity"
    _ -> Left "operand must contain exactly one formal var"

-- | Pure source admission plus physical emission. Production arguments are
-- w[0]/w[1], with the result in w[0]; MethodSpec cannot remap these banks.
projectCharPredicatePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectCharPredicatePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Char# argument banks must be exactly (0,1)")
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
  rep "int" "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- formal a
      second <- formal b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Char# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "char predicate is not a primop")
  rep "int" "result_reps" body
  values <- items "args" body
  predicate <- case values of
    [a, b] -> do
      left <- operand formals a
      right <- operand formals b
      predicateCode opName left right
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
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

-- Physical long wrap is intentional for the ordered four: adding this bias
-- preserves every bit and changes signed order to unsigned order. Char
-- code points are non-negative so the bias is a monotone rotation here;
-- eq/ne compare raw lanes (sign-agnostic) with OIfeq.
predicateCode :: String -> [Op] -> [Op] -> Either String [Op]
predicateCode name left right = case name of
  "ltChar#" -> Right (emit (biased left ++ biased right) OIflt 1 0)
  "gtChar#" -> Right (emit (biased right ++ biased left) OIflt 1 0)
  "leChar#" -> Right (emit (biased right ++ biased left) OIflt 0 1)
  "geChar#" -> Right (emit (biased left ++ biased right) OIflt 0 1)
  "eqChar#" -> Right (emit (left ++ right) OIfeq 1 0)
  "neChar#" -> Right (emit (left ++ right) OIfeq 0 1)
  _ -> Left ("operation is not a direct Char# predicate: " ++ name)
  where
    biased loads = loads ++ [OLdcLong (-9223372036854775808), OLAdd]
    emit :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
    emit loads branch taken fall = loads
      ++ [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
         , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
         , OLdcLong taken, OLStore 6
         , OLabel "predicate_join" [0, 1, 2, 4, 6] ]
