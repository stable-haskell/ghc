-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned whole-method lowering of direct unary Word8# arithmetic
-- (plusWord8#/subWord8#/timesWord8#) with exactly one Word8# number literal.
--
-- Caller prerequisites: bounded input and complete canonical/schema/header/
-- semantic validation of the pinned normalized JSTG document. This worker
-- gate is not another validator. Hashes assert the actual source/document
-- bytes; they are not semantic proofs. MethodSpec is the compiler-recorded
-- target, independently checked by the unchanged Java plan bridge.
--
-- Pinned primops.txt.pp:338/342/344 declares plusWord8#/subWord8#/timesWord8#
-- as Word8# -> Word8# -> Word8#.
-- Primops.Spec and SizedFamily retain distinct WORD8 reps in the existing
-- long word bank. EmitterSupport.narrow unsigned8 semantics are x & 255:
-- arithmetic wraps modulo 256 and zero-extends. The complete physical v1.1
-- method below spells those existing operations; no Java lowering decision,
-- opcode, carrier, runtime call or safepoint is introduced. RETURN2 uses the
-- existing explicit Haskell-stack ABI.
--
-- Admit only a closed/reentrant/lifted top-level worker with ONE DISTINCT
-- ordinal-bearing local [word8] formal and a direct
-- plusWord8#/subWord8#/timesWord8# body over exactly that formal (in full
-- identity) plus ONE bounded canonical number/word8 literal 0..255,
-- either operand position with source order preserved. The var-var lane
-- (Word8Arithmetic) explicitly excludes literals, so this literal leg is
-- disjoint: both-var, both-literal, two-formal wrappers, captures and
-- narrow8Word# are refused here, never reshaped to fit.
module SizedWordArithmeticLiteral (projectSizedWordArithmeticLiteralPlan) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (foldl', nub)
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | length (nub (map fst fields)) == length fields = Right fields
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
  unless (length names == length fields && all (`elem` names) (map fst fields))
    (Left (site ++ ": unsupported or missing keys"))

word8Rep :: String -> Fields -> Either String ()
word8Rep name fields = do
  reps <- items name fields
  unless (reps == [JStr "word8"]) (Left (name ++ ": expected exactly [word8]"))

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

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  word8Rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Parse only bounded canonical unsigned ASCII decimal 0..255, then carry
-- the exact small value to the existing OLdcLong wire vocabulary. The
-- canonical spelling (no sign, no leading zeros, no whitespace) mirrors
-- the committed unsigned literal lanes; the 255 bound is the Word8#
-- admission range, not a parser default.
word8Literal :: JVal -> Either String Integer
word8Literal value = do
  literalFields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] literalFields
  tag <- text "l" literalFields
  rep <- text "type" literalFields
  unless (tag == "number" && rep == "word8") (Left "literal is not number/word8")
  digits <- text "value" literalFields
  unless (length digits <= 3 && canonical digits)
    (Left "word8 literal is not bounded canonical unsigned ASCII decimal")
  let number = foldl' (\n c -> n * 10 + toInteger (ord c - ord '0')) 0 digits
  unless (number <= 255) (Left "word8 literal exceeds 255")
  Right number
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False

-- Full identity equality includes ordinal, namespace and qualification;
-- a same-short-name impostor cannot change either ordered source operand.
-- Either position is admitted with source order preserved.
operand :: Ident -> JVal -> Either String ([Op], Bool)
operand onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- word8Literal literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or word8 lit"

-- | Fixed ABI: input w[0], result w[0], long locals 2/4. The single live
-- argument bank is fixed at w[0]: msBankX must be 0 and the emission
-- hardcodes bank index 0, so the spec cannot remap traffic. msBankY names
-- no second formal and is inert here (no second bank read exists to remap).
projectSizedWordArithmeticLiteralPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectSizedWordArithmeticLiteralPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0)
    (Left "single Word8# argument bank must be exactly 0")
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
  word8Rep "type_reps" rhs
  args <- items "args" rhs
  onlyFormal <- case args of
    [one] -> formal one
    _ -> Left "worker arity is not exactly one Word8# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusWord8#") -> Right OLAdd
    ("primop", "subWord8#") -> Right OLSub
    ("primop", "timesWord8#") -> Right OLMul
    _ -> Left ("operation is not direct Word8# plusWord8#/subWord8#/timesWord8#: "
      ++ opKind ++ " " ++ opName)
  word8Rep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand onlyFormal a
      (right, rightLiteral) <- operand onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "unary word8-literal body requires exactly one formal var and one literal")
      Right (left ++ right)
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = [OLabel "entry" [0, 1]]
        ++ readBank 0 2
        ++ loads ++ [physical, OLdcLong 255, OLAnd, OLStore 4]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
