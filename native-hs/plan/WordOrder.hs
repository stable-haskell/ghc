-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native direct unsigned Word# order, returning primitive Int# 0/1.
--
-- Caller prerequisites: full pinned canonical/schema/header/semantic
-- validation and bounded inputs, raw-byte source/document hashes from the
-- established provider, and the actual compiler-resolved MethodSpec target.
-- This is a worker projector, not a document validator or hashing provider.
--
-- Exact closed reentrant top[lifted] two-word worker, direct original
-- ltWord#/leWord#/gtWord#/geWord#, int closure/result annotations, formal
-- var leaves only. Word64/Int# formals, literals, casts, calls and cases refuse.
-- The actual envelope must be demonstrated by fresh capture before admission
-- is claimed. Pinned207 boot docs contain all4 two-arg/result[int] operations
-- nested (BigNat eb1cb354..., Backend.Native9043dbfa..., Natural877d2b9c...)
-- but ZERO direct comparison closure bodies. Fixture capture is still a bet.
--
-- Bias BOTH words by wrapped addition of -2^63 before signed lcmp. This
-- rotates unsigned 0..2^64-1 monotonically onto signed -2^63..2^63-1;
-- it is not subtraction of the two operands. Then invert/swap the existing
-- less-than branch as required. Slots/bank/RETURN and explicit stack stay
-- the existing predicate pattern; no invokes, safepoints or new IR.
module WordOrder (projectWordOrderPlan, object, field, fieldsMap, assemble) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 replaces the quadratic admission idioms shared by the
-- Word#/Word8#/Word16#/Word32#/Word64# plan projectors with single-pass
-- @O(N log N)@ builders: 'object' detects duplicate keys with a strict
-- 'Set' probe instead of @nub@, 'field' resolves keys through a strict
-- 'Map' instead of repeated linear 'lookup' scans, identity and exact-key
-- membership uses 'Set' subset probes instead of @`elem`@ filters, closed
-- primop tables resolve through a 'Map', and operand/code fragments combine
-- with 'assemble' (each element consed once, left-to-right) instead of
-- per-node @(++)@. Outputs and refusal verdicts are byte-identical.
fieldsMap :: Fields -> Map.Map String JVal
fieldsMap = Map.fromList

-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

-- | Closed identity attribute names (See Note [B3 Plan Word Arith Perf]).
allowedIdentityKeys :: Set.Set String
allowedIdentityKeys = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | Set.size (Set.fromList (map fst fields)) == length fields = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

field :: String -> Fields -> Either String JVal
field name fields = maybe (Left ("missing field: " ++ name)) Right (Map.lookup name (fieldsMap fields))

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
canonicalOrd "0" = True
canonicalOrd digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalOrd [] = False

-- Gate.readIdent carries all six fields, but deliberately accepts shallow
-- shapes. Close the value-identity shape here before using its full Eq.
valueIdent :: String -> JVal -> Either String Ident
valueIdent site value = do
  fields <- object site value
  let table = fieldsMap fields
  unless (Set.fromList (map fst fields) `Set.isSubsetOf` allowedIdentityKeys)
    (Left (site ++ ": unsupported identity field"))
  entity <- text "entity" fields
  name <- text "name" fields
  namespace <- text "ns" fields
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case Map.lookup "ord" table of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (Map.lookup "unit" table, Map.lookup "module" table) of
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
projectWordOrderPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectWordOrderPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Word# argument banks must be exactly (0,1)")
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
    _ -> Left "worker arity is not exactly two Word# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "unsigned order is not a primop")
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
      code = assemble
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

-- Physical long wrap is intentional: adding this bias preserves every bit
-- and changes signed order to unsigned order, including the high-bit seam.
predicateCode :: String -> [Op] -> [Op] -> Either String [Op]
predicateCode name left right = case name of
  "ltWord#" -> Right (emit (assemble [biased left, biased right]) 1 0)
  "gtWord#" -> Right (emit (assemble [biased right, biased left]) 1 0)
  "leWord#" -> Right (emit (assemble [biased right, biased left]) 0 1)
  "geWord#" -> Right (emit (assemble [biased left, biased right]) 0 1)
  _ -> Left ("operation is not direct unsigned Word# order: " ++ name)
  where
    biased loads = assemble
      [ loads
      , [OLdcLong (-9223372036854775808), OLAdd]
      ]
    emit loads taken fall = assemble
      [ loads
      , [ OLCmp, OIflt "predicate_taken", OLdcLong fall, OLStore 6
         , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
         , OLdcLong taken, OLStore 6
         , OLabel "predicate_join" [0, 1, 2, 4, 6] ]
      ]
