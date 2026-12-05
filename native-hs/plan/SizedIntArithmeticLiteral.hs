-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned whole-method lowering of direct unary Int8#/Int16#/Int32#
-- addition, subtraction and multiplication with one matching number literal.
--
-- Caller prerequisites: bounded input and complete canonical/schema/header/
-- semantic validation of the pinned normalized JSTG document. This worker
-- gate is not another validator. Hashes assert the actual source/document
-- bytes; they are not semantic proofs. MethodSpec is the compiler-recorded
-- target, independently checked by the unchanged Java plan bridge.
--
-- Pinned primops.txt.pp:288/292/294 and 399/403/405 declare the direct
-- add/subtract/multiply primops at Int8#, Int16#, and Int32# widths.
-- Primops.Spec and SizedFamily retain distinct INT8/INT16/INT32 reps in the
-- existing long word bank. EmitterSupport.narrow signed widths use
-- (x << 56/48/32) >> 56/48/32: arithmetic wraps modulo each width and
-- sign-extends. The complete physical v1.2
-- method below spells those existing operations; no Java lowering decision,
-- opcode, carrier, runtime call or safepoint is introduced. RETURN2 uses the
-- existing explicit Haskell-stack ABI.
--
-- Admit only a closed/reentrant/lifted top-level worker with ONE DISTINCT
-- ordinal-bearing local [int8]/[int16]/[int32] formal and a matching-width direct
-- arithmetic primop over exactly that formal (in full identity) plus ONE
-- bounded canonical signed literal, either operand position with source
-- order preserved. The binary arithmetic lanes explicitly exclude literals,
-- so this literal leg is disjoint. Cross-widths and other shapes are refused.
module SizedIntArithmeticLiteral (projectSizedIntArithmeticLiteral) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel hiding (exactKeys)
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | Set.size (Set.fromList (map fst fields)) == length fields = Right fields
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

oneRep :: String -> String -> Fields -> Either String ()
oneRep name expected fields = do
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
formal repName value = do
  fields <- object "formal" value
  exactKeys "formal" ["id", "reps"] fields
  oneRep "reps" repName fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Parse only bounded canonical signed ASCII decimal for the selected width, then carry
-- the exact small value to the existing OLdcLong wire vocabulary. Canonical
-- signed decimal spelling rejects plus signs, leading zeros and negative zero;
-- the bounded parser accepts only the selected width's signed range.
intLiteral :: String -> Integer -> Int -> JVal -> Either String Integer
intLiteral repName minimumValue maxDigits value = do
  literalFields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] literalFields
  tag <- text "l" literalFields
  rep <- text "type" literalFields
  unless (tag == "number" && rep == repName) (Left ("literal is not number/" ++ repName))
  digits <- text "value" literalFields
  unless (length digits <= maxDigits && canonicalSigned digits)
    (Left (repName ++ " literal is not bounded canonical signed ASCII decimal"))
  let number = read digits :: Integer
  unless (number >= minimumValue && number <= negate minimumValue - 1)
    (Left (repName ++ " literal is outside signed range"))
  Right number
  where
    canonicalSigned "0" = True
    canonicalSigned ('-' : first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonicalSigned (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonicalSigned [] = False

-- Full identity equality includes ordinal, namespace and qualification;
-- a same-short-name impostor cannot change either ordered source operand.
-- Either position is admitted with source order preserved.
operand :: String -> Integer -> Int -> Ident -> JVal -> Either String ([Op], Bool)
operand repName minimumValue maxDigits onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- intLiteral repName minimumValue maxDigits literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or matching-width literal"

-- | Fixed ABI: input w[0], result w[0], long locals 2/4. The single live
-- argument bank is fixed at w[0]: msBankX must be 0 and the emission
-- hardcodes bank index 0, so the spec cannot remap traffic. msBankY names
-- no second formal and is inert here (no second bank read exists to remap).
projectSizedIntArithmeticLiteral :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectSizedIntArithmeticLiteral want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV12 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0)
    (Left "single sized Int# argument bank must be exactly 0")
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
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  (repName, width, physical) <- case (opKind, opName) of
    ("primop", "plusInt8#") -> Right ("int8", 8, OLAdd)
    ("primop", "subInt8#") -> Right ("int8", 8, OLSub)
    ("primop", "timesInt8#") -> Right ("int8", 8, OLMul)
    ("primop", "plusInt16#") -> Right ("int16", 16, OLAdd)
    ("primop", "subInt16#") -> Right ("int16", 16, OLSub)
    ("primop", "timesInt16#") -> Right ("int16", 16, OLMul)
    ("primop", "plusInt32#") -> Right ("int32", 32, OLAdd)
    ("primop", "subInt32#") -> Right ("int32", 32, OLSub)
    ("primop", "timesInt32#") -> Right ("int32", 32, OLMul)
    _ -> Left ("operation is not direct Int8#/Int16#/Int32# add/subtract/multiply: " ++ opKind ++ " " ++ opName)
  let minimumValue = negate (2 ^ (width - 1))
      maxDigits = width `div` 3 + 2
  oneRep "type_reps" repName rhs
  oneRep "result_reps" repName body
  args <- items "args" rhs
  onlyFormal <- case args of
    [one] -> formal repName one
    _ -> Left ("worker arity is not exactly one " ++ repName ++ " formal")
  values <- items "args" body
  loads <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand repName minimumValue maxDigits onlyFormal a
      (right, rightLiteral) <- operand repName minimumValue maxDigits onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "unary sized-int literal body requires exactly one formal var and one literal")
      Right (left ++ right)
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      shift = toInteger (64 - width)
      code = [OLabel "entry" [0, 1]]
        ++ readBank 0 2
        ++ loads ++ [physical, OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore 4]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
