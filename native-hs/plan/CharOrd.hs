-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary Char# ordinal, returning primitive Int#.
--
-- Caller prerequisites: pinned canonical/schema/header/semantic
-- validation and bounded inputs, raw-byte source/document hashes from the
-- established provider, and the actual compiler-resolved MethodRef target.
-- This is a worker projector, not a document validator or hashing provider.
--
-- Exactly one qualified top[lifted], closed reentrant unary worker. A
-- Char# formal uses the JSTG scalar vocabulary rep "word" (there is NO
-- "char" rep in Ast.hs); the closure type_reps and the direct op
-- result_reps are both [int]. Only the original unary ord# on the sole
-- exact full local formal identity admits; literals, boxes, calls, cases,
-- lets, captures and any other primop refuse.
--
-- Pinned GHC declares the GenPrimOp @ord# :: Char# -> Int#@ (unary) and
-- registers it as @unarySpec(charEmitters, "ord#", Rep.WORD, Rep.INT)@:
-- Char# arrives in a Fiber word lane and the Int# result occupies a word
-- lane, so lowering is the unchanged word->int identity copy. @chr#
-- (Int# -> Char#) is EXPLICITLY OUT OF SCOPE: its range/truncation
-- semantics are separate and it never admits here.
--
-- Production input is w[0], with the result in w[0]; MethodRef carries no
-- bank remapping (the parent route enforces bank0). Slots/result/RETURN
-- and explicit stack stay the existing physical pattern; no invokes,
-- safepoints or new IR. The actual direct envelope must be demonstrated
-- by fresh capture before admission is claimed.
module CharOrd (projectCharOrdPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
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

singleRep :: String -> String -> Fields -> Either String ()
singleRep expected name fields = do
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

-- Close the shallow Gate reader before comparing all six identity fields.
-- This lane is ns=v, for which the schema excludes a parent field.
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
  singleRep "word" "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- | No bank configuration: exactly one Char# argument in w[0], Int# result
-- in w[0]. The v1 admission gate carries the v1/v1.1 bounded canonical
-- b<label> method law; physical-op caps are unchanged.
projectCharOrdPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectCharOrdPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  case mName method of
    'b' : digits | canonicalOrd digits -> Right ()
    _ -> Left "method name is not canonical b<label> within int32"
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
  singleRep "int" "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal only
    _ -> Left "worker arity is not exactly one Char# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop" && opName == "ord#")
    (Left ("operation is not direct ord#: " ++ opKind ++ " " ++ opName))
  singleRep "int" "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "ord# operand must contain exactly one var"
    _ -> Left "ord# arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
