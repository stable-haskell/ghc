-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned whole-method lowering of direct unary Word8#/Word16#/Word32#
-- arithmetic with exactly one same-width bounded unsigned number literal.
--
-- Caller prerequisites: bounded input and complete canonical/schema/header/
-- semantic validation of the pinned normalized JSTG document. This worker
-- gate is not another validator. Hashes assert the actual source/document
-- bytes; they are not semantic proofs. MethodSpec is the compiler-recorded
-- target, independently checked by the unchanged Java plan bridge.
--
-- The pinned primops declare the corresponding Word8#/Word16#/Word32# operators.
-- Primops.Spec and SizedFamily retain distinct reps in the existing long
-- word bank. EmitterSupport.narrow semantics are x & (2^width-1):
-- arithmetic wraps at the declared width and zero-extends. The complete physical v1.1
-- method below spells those existing operations; no Java lowering decision,
-- opcode, carrier, runtime call or safepoint is introduced. RETURN2 uses the
-- existing explicit Haskell-stack ABI.
--
-- Admit only a closed/reentrant/lifted top-level worker with ONE DISTINCT
-- ordinal-bearing local supported word formal and a direct
-- plus/sub/times body over exactly that formal (in full identity) plus ONE
-- bounded canonical same-rep literal (Word8 0..255, Word16 0..65535 or
-- Word32 0..4294967295),
-- either operand position with source order preserved. Existing var-var
-- arithmetic lanes explicitly exclude literals, so this literal leg is
-- disjoint: both-var, both-literal, two-formal wrappers, captures and
-- narrow8Word# are refused here, never reshaped to fit.
module SizedWordArithmeticLiteral (projectSizedWordArithmeticLiteralPlan) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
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

wordRep :: String -> String -> Fields -> Either String ()
wordRep expected name fields = do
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
  fields <- object "formal" value
  wordRep rep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Parse only bounded canonical unsigned ASCII decimal within the selected
-- unsigned word width, then carry the value to the existing OLdcLong wire
-- vocabulary. Canonical spelling (no sign, no leading zeros, no whitespace)
-- mirrors committed unsigned literal lanes; the selected primitive
-- supplies the actual Word8#/Word16#/Word32# admission bound.
wordLiteral :: String -> Integer -> JVal -> Either String Integer
wordLiteral expectedRep upperBound value = do
  literalFields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] literalFields
  tag <- text "l" literalFields
  rep <- text "type" literalFields
  unless (tag == "number" && rep == expectedRep) (Left "literal is not number/expected word rep")
  digits <- text "value" literalFields
  unless (length digits <= 10 && canonical digits)
    (Left "word literal is not bounded canonical unsigned ASCII decimal")
  let number = decimalValue digits
  unless (number <= upperBound) (Left "word literal exceeds representation bound")
  Right number
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False
    -- Total: explicit strict recursion over decimal digits (no bare 'foldl'').
    decimalValue :: String -> Integer
    decimalValue = go 0
      where
        go :: Integer -> String -> Integer
        go n [] = n
        go n (c : rest) =
          let n' = n * 10 + toInteger (ord c - ord '0')
          in n' `seq` go n' rest

-- Full identity equality includes ordinal, namespace and qualification;
-- a same-short-name impostor cannot change either ordered source operand.
-- Either position is admitted with source order preserved.
operand :: String -> Integer -> Ident -> JVal -> Either String ([Op], Bool)
operand rep upperBound onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- wordLiteral rep upperBound literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or same-width word lit"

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
    (Left "single word argument bank must be exactly 0")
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
  args <- items "args" rhs
  formalValue <- case args of
    [one] -> Right one
    _ -> Left "worker arity is not exactly one supported word formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  (rep, upperBound, physical) <- case (opKind, opName) of
    ("primop", "plusWord8#") -> Right ("word8", 255, OLAdd)
    ("primop", "subWord8#") -> Right ("word8", 255, OLSub)
    ("primop", "timesWord8#") -> Right ("word8", 255, OLMul)
    ("primop", "plusWord16#") -> Right ("word16", 65535, OLAdd)
    ("primop", "subWord16#") -> Right ("word16", 65535, OLSub)
    ("primop", "timesWord16#") -> Right ("word16", 65535, OLMul)
    ("primop", "plusWord32#") -> Right ("word32", 4294967295, OLAdd)
    ("primop", "subWord32#") -> Right ("word32", 4294967295, OLSub)
    ("primop", "timesWord32#") -> Right ("word32", 4294967295, OLMul)
    _ -> Left ("operation is not direct supported Word8#/Word16#/Word32# arithmetic: "
      ++ opKind ++ " " ++ opName)
  onlyFormal <- formal rep formalValue
  wordRep rep "type_reps" rhs
  wordRep rep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand rep upperBound onlyFormal a
      (right, rightLiteral) <- operand rep upperBound onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "word-literal body requires exactly one formal var and one literal")
      Right (left ++ right)
    _ -> Left "binary operation arity is not two"
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = [OLabel "entry" [0, 1]]
        ++ readBank 0 2
        ++ loads ++ [physical, OLdcLong upperBound, OLAnd, OLStore 4]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan
