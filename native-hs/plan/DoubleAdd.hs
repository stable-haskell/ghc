-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Closed Double# addition under the adopted ADR0026 v1.4 gate, per the ADR 0028 FP amendment.
--
-- This source projector admits only a top-level, closed, reentrant worker
-- with two ordered [double] formals and one direct +## operation. It
-- lowers through existing Fiber.w banks and long locals; the Java stack is
-- transient and the existing (Fiber)I/RETURN2 ABI is unchanged. Source
-- envelope checks live here; plan hashes are provenance assertions only.
--
-- The pinned GHC DoubleAddOp name is +## (primops/vendor/primops.txt.pp
-- and generated table.jsonl row 268). plusDouble# is a phantom name: it is
-- explicitly refused, never admitted.
module DoubleAdd (projectDoubleAddPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV14)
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

doubleRep :: String -> Fields -> Either String ()
doubleRep name fields = do
  reps <- items name fields
  unless (reps == [JStr "double"]) (Left (name ++ ": expected exactly [double]"))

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

-- Gate.readIdent accepts shallow shapes; close the value-identity shape
-- before relying on Ident's complete equality.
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
  doubleRep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

doubleOperand :: Ident -> Int -> JVal -> Either String [Op]
doubleOperand expected slot value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      unless (ident == expected) (Left "operand.var is not its exact ordered formal identity")
      Right [OLLoad slot, OLongBitsToDouble]
    _ -> Left "operand must contain exactly one ordered formal var"

-- | Validate the narrow source envelope and lower it to explicit JVM FP ops.
-- Arguments are the compiler's actual method/bank assignment and original
-- source/document hash assertions; hashes do not prove source semantics.
projectDoubleAddPlan
  :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectDoubleAddPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV14 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Double# argument banks must be exactly (0,1)")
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
  doubleRep "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- formal a
      second <- formal b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Double# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == "+##")
    (Left ("operation is not direct +##: " ++ opKind ++ " " ++ opName))
  doubleRep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> (++) <$> doubleOperand (fst formals) 2 a <*> doubleOperand (snd formals) 4 b
    _ -> Left "+## arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , loads
        , [ODAdd, ODoubleToRawLongBits, OLStore 6]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
