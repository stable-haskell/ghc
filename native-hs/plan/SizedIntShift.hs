-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Original signed Int8#/Int16#/Int32# shifts with a dynamic Int# count.
--
-- Caller prerequisites: bounded pinned-jvm64 JSTG, complete canonical/schema/
-- header/semantic admission, established hashes of actual source/document
-- bytes, and compiler-recorded MethodSpec. Hashes assert provenance, not
-- semantic equivalence or freshness. Fresh native-GHC/JAR evidence is owed.
--
-- FACT: primops/PIN.json pins GHC 2c2ebfa8 and vendor SHA256 8ef00edb...;
-- primops.txt.pp:314-316,424-426,534-536 declare IntN# -> Int# -> IntN#.
-- Pinned compiler/GHC/StgToCmm/Prim.hs:1285-1287,1331-1333,1377-1379
-- maps these to MO_Shl/MO_S_Shr/MO_U_Shr WN. Cmm/MachOp.hs:140 requires
-- counts in [0,N). The N-bit result is sign-extended in the LONG carrier.
--
-- FACT: jvm/compiler/src/ghcjvm/compiler/SizedFamily.java's signed branch
-- emits left shift then signed narrowing; arithmetic right uses lshr; logical
-- right first zero-extends the N-bit pattern, uses lushr, then sign-narrows.
-- For valid counts, L is signedN(x*2^n), RA is floor(x/2^n), and RL is
-- signedN((x mod 2^N) div 2^n). RL at count zero must restore negative x.
-- Without the PRE-shift mask, a negative carrier's upper sign bits leak into
-- RL. Without POST-shift signed narrowing, count-zero RL is noncanonical.
-- Counts outside 0..N-1 have no oracle here; JVM count masking proves no GHC
-- compatibility. No runtime range check is added to an unchecked primitive.
--
-- Reuse only native-plan-v1.3's initialized LONG lload/l2i/shift triple,
-- v1.1 masks and v1.2 literal shift pairs. No new operation/gate/ABI/carrier.
-- Fixed banks 0/1, slots 2/4/6, result w[0], explicit RETURN2, at most 29 ops.
-- Admit only one original direct op, qualified top lifted/closed/reentrant,
-- ordered [intN],[int] formals and [intN] closure/result. Exact full local
-- value identities require canonical ord and parent ABSENT; no namespace
-- rewriting, aliases, literals, captures, calls, cases or foreign operations.
module SizedIntShift (projectSizedIntShiftPlan) where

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

-- Sign-extend the low N bits using the existing v1.2 literal-count pair.
-- Its constants, and the RL input masks, come only from the closed op table.
signNarrow :: Integer -> [Op]
signNarrow amount = [OLdcInt amount, OLShl, OLdcInt amount, OLShr]

shiftRow :: String -> Maybe (String, Op, [Op], [Op])
shiftRow name = lookup name
  [ ("uncheckedShiftLInt8#", ("int8", OLShl, [], signNarrow 56))
  , ("uncheckedShiftRAInt8#", ("int8", OLShr, [], []))
  , ("uncheckedShiftRLInt8#", ("int8", OLUShr, [OLdcLong 255, OLAnd], signNarrow 56))
  , ("uncheckedShiftLInt16#", ("int16", OLShl, [], signNarrow 48))
  , ("uncheckedShiftRAInt16#", ("int16", OLShr, [], []))
  , ("uncheckedShiftRLInt16#", ("int16", OLUShr, [OLdcLong 65535, OLAnd], signNarrow 48))
  , ("uncheckedShiftLInt32#", ("int32", OLShl, [], signNarrow 32))
  , ("uncheckedShiftRAInt32#", ("int32", OLShr, [], []))
  , ("uncheckedShiftRLInt32#", ("int32", OLUShr, [OLdcLong 4294967295, OLAnd], signNarrow 32))
  ]

-- | Fixed ABI: value w[0], count w[1], locals 2/4, result local 6 -> w[0].
projectSizedIntShiftPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectSizedIntShiftPlan want method docHash sourceHash doc = do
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
  (rep, physical, before, after) <- maybe
    (Left ("operation is outside the sized Int shift table: " ++ opName)) Right (shiftRow opName)
  singleRep rep "type_reps" rhs
  singleRep rep "result_reps" body
  args <- items "args" rhs
  (valueFormal, countFormal) <- case args of
    [value, count] -> do
      valueIdentified <- formal rep value
      countIdentified <- formal "int" count
      unless (valueIdentified /= countIdentified) (Left "worker has duplicate formal identities")
      Right (valueIdentified, countIdentified)
    _ -> Left "worker arity is not exactly two IntN#/Int# formals"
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
        ++ [OLLoad 2] ++ before ++ [OLLoad 4, OL2I, physical]
        ++ after ++ [OLStore 6]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
