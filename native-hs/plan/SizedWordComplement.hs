-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned direct Word8#/Word16#/Word32# complement admission and lowering.
--
-- Caller prerequisites: pinned canonical/schema/header/semantic validation,
-- jvm64 machine profile and bounded input. Established providers bind the
-- exact source/document bytes; hash arguments are assertions, not proofs.
-- MethodSpec carries the actual compiler-recorded owner/entry label, which
-- the unchanged downstream bridge checks. The single live argument bank is
-- fixed at w[0]: msBankX must be 0 and the emission hardcodes bank index 0,
-- so the spec cannot remap traffic. msBankY names no second formal and is
-- inert here (no second bank read exists to remap).
--
-- Exactly one qualified, closed reentrant Word8#/Word16#/Word32# closure;
-- binder [lifted], ordinal-bearing local [word8]/[word16]/[word32] formal,
-- matching type_reps/result_reps, direct primop
-- notWord8#/notWord16#/notWord32# on that exact full local identity. No
-- literal, coercion, boxed word, wide relabeled rep, capture, case, call or
-- let is admitted. Slot 2 receives w[0], slot 4 receives the
-- XOR-against-per-width-mask result over existing old IR (OLLoad 2,
-- OLdcLong mask, OLXor with the frozen v1.1 LONG,LONG->LONG carrier), then
-- w[0] receives that result and the block returns Abi.RETURN (=2). Like the
-- Word64# not64# lane, whose all-ones mask is the 64-bit special case, the
-- single XOR both complements and narrows: for masks 255/65535/4294967295,
-- x `xor` mask equals (~x) mod 2^n for every canonical WordN# input. All physical
-- instructions, slots and bank transfer are Haskell-owned, with no RTS call,
-- reference-bank mutation, image allocation, new opcode, new carrier, new
-- bank, registration or shared-op change.
--
-- Pinned GHC primops rows declare notWord8#/notWord16#/notWord32# as the
-- unary sized-word complement operators (each spelling is present in the
-- repo's tests/primops/s2b_golden.json). Those declarations are demand
-- evidence, NOT source-shape proof. Fresh pinned capture of
-- fixtures/not-word8, fixtures/not-word16 and fixtures/not-word32 Main.hs
-- must confirm the ORIGINAL direct bodies before this projector is accepted
-- or wired. Pure synthetic checks do not supply that capture or native/JAR
-- qualification. Abandon (never synthesize) any producer shape the pinned
-- frontend does not emit. Every other operation -- including the
-- and#/or#/xor# families, signed narrow/negate lanes and literal-shape
-- workers -- is refused.
module SizedWordComplement (projectSizedWordComplementPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel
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

exactRep :: String -> String -> Fields -> Either String ()
exactRep expected name fields = do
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
-- This lane is ns=v, for which the schema excludes a parent field.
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
formal expected value = do
  fields <- object "formal" value
  exactRep expected "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Closed source table: caller input never supplies a mask or opcode.
-- Similar-looking Word#/Int#/sized arithmetic, conversions, binary bit ops
-- and shifts must not reuse these rows.
complement :: String -> Maybe (String, Integer)
complement name = lookup name
  [ ("notWord8#", ("word8", 255))
  , ("notWord16#", ("word16", 65535))
  , ("notWord32#", ("word32", 4294967295))
  ]

-- | Pure source admission plus physical emission. The production argument is
-- w[0], with the result in w[0]; MethodSpec cannot remap this bank.
projectSizedWordComplementPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectSizedWordComplementPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0)
    (Left "single sized-word argument bank must be exactly 0")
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
  unless (opKind == "primop") (Left "operation kind is not primop")
  (rep, mask) <- maybe
    (Left ("operation is not direct notWord8#/notWord16#/notWord32#: " ++ opName))
    Right (complement opName)
  exactRep rep "type_reps" rhs
  exactRep rep "result_reps" body
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal rep only
    _ -> Left "worker arity is not exactly one sized-word formal"
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "complement operand must contain exactly one var"
    _ -> Left "complement arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLdcLong mask, OLXor, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
