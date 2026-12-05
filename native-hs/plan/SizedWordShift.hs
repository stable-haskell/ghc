-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned original Word8#/Word16#/Word32# dynamic-count shifts.
--
-- Caller prerequisites: bounded pinned-jvm64 JSTG with full canonical,
-- schema, header and semantic admission, established actual source/document
-- hashes and compiler-recorded MethodSpec. Hashes are caller assertions,
-- not semantic or freshness proof. Fresh native-GHC/JAR qualification is owed.
--
-- primops/PIN.json pins GHC 2c2ebfa8 and primops.txt.pp SHA256 8ef00edb...;
-- vendor rows 374-375/484-485/594-595 declare WordN# -> Int# -> WordN#.
-- Pinned compiler/GHC/StgToCmm/Prim.hs:1310-1311,1356-1357,1402-1403
-- maps WordNSllOp/WordNSrlOp to MO_Shl/MO_U_Shr WN; pinned
-- compiler/GHC/Cmm/MachOp.hs:140 requires counts in [0,widthInBits).
-- Thus the valid-count arithmetic is (x * 2^n) mod 2^N or x div 2^n,
-- with 0 <= n < N. Out-of-range unchecked counts have no oracle here;
-- JVM masking must not be presented as GHC compatibility.
--
-- jvm/compiler/src/ghcjvm/compiler/SizedFamily.java uses LONG carriers,
-- lload/l2i/shift and a low-N-bit mask for left shifts only. We spell that
-- same physical traffic using existing native-plan-v1.3 and v1.1 operations:
-- masks 255/65535/4294967295, no new operation, gate, ABI or carrier.
-- Right shift needs no mask for canonical zero-extended WordN# inputs.
-- The selected worker is top-level lifted, closed, reentrant, and has two
-- distinct full local value identities with exact [wordN],[int] source order.
-- No alias, literal, capture, call, foreign op, case or namespace rewriting.
-- This is a bounded explicit-bank RETURN2 leaf, not Java-stack control state.
module SizedWordShift (projectSizedWordShiftPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV13)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | Set.size (Set.fromList (map fst fields)) == length fields = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

exactObject :: String -> [String] -> JVal -> Either String Fields
exactObject site expected value = do
  fields <- object site value
  unless (length fields == length expected && all (`elem` expected) (map fst fields))
    (Left (site ++ ": unexpected or missing object keys"))
  Right fields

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
  unless (all (`elem` ["entity", "module", "name", "ns", "unit", "ord"])
      (map fst fields)) (Left (site ++ ": unsupported identity field"))
  entity <- text "entity" fields
  name <- text "name" fields
  namespace <- text "ns" fields
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case lookup "ord" fields of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (lookup "unit" fields, lookup "module" fields) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

formal :: String -> JVal -> Either String Ident
formal rep value = do
  fields <- exactObject "formal" ["id", "reps"] value
  singleRep rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Exact source order and full identifier of one operand position.
formalVariable :: String -> Ident -> JVal -> Either String ()
formalVariable site onlyFormal value = do
  fields <- object site value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent (site ++ ".var") variable
      unless (ident == onlyFormal) (Left (site ++ ".var is not the exact formal identity"))
    _ -> Left (site ++ " must contain exactly one formal var")

-- Closed source table: no external width, rep, direction or opcode selector.
-- Right shifts preserve the ABI's zero extension; left shifts must narrow.
shiftRow :: String -> Maybe (String, Op, Maybe Integer)
shiftRow name = lookup name
  [ ("uncheckedShiftLWord8#", ("word8", OLShl, Just 255))
  , ("uncheckedShiftRLWord8#", ("word8", OLUShr, Nothing))
  , ("uncheckedShiftLWord16#", ("word16", OLShl, Just 65535))
  , ("uncheckedShiftRLWord16#", ("word16", OLUShr, Nothing))
  , ("uncheckedShiftLWord32#", ("word32", OLShl, Just 4294967295))
  , ("uncheckedShiftRLWord32#", ("word32", OLUShr, Nothing))
  ]

-- | Fixed ABI: value w[0], count w[1], locals 2/4, result local 6 -> w[0].
projectSizedWordShiftPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectSizedWordShiftPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV13 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "value/count argument banks must be exactly (0,1)")
  case msName method of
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
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= exactObject "rhs.body.op" ["k", "name"]
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "operation kind is not primop")
  (rep, physical, mask) <- maybe
    (Left ("operation is outside the sized Word shift table: " ++ opName)) Right (shiftRow opName)
  singleRep rep "type_reps" rhs
  singleRep rep "result_reps" body
  args <- items "args" rhs
  (valueFormal, countFormal) <- case args of
    [value, count] -> do
      valueIdentified <- formal rep value
      countIdentified <- formal "int" count
      unless (valueIdentified /= countIdentified) (Left "worker has duplicate formal identities")
      Right (valueIdentified, countIdentified)
    _ -> Left "worker arity is not exactly two WordN#/Int# formals"
  values <- items "args" body
  case values of
    [variable, counter] -> do
      formalVariable "shift value" valueFormal variable
      formalVariable "shift count" countFormal counter
    _ -> Left "shift operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = [OLabel "entry" [0, 1]]
        ++ readBank 0 2
        ++ readBank 1 4
        ++ [OLLoad 2, OLLoad 4, OL2I, physical]
        ++ maybe [] (\bits -> [OLdcLong bits, OLAnd]) mask ++ [OLStore 6]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
