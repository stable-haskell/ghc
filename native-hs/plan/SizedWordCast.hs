-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Haskell-owned direct Word8#/Word16#/Word32# <-> Word# casts.
--
-- Caller prerequisites: bounded, fully validated JSTG and established hashes
-- for the exact source and document bytes. MethodRef is compiler-recorded.
-- Hashes are assertions, not freshness or semantic proof. Fresh fixture
-- capture, automatic selection, native-GHC differential, and JAR replay are
-- separate evidence and remain required.
--
-- The closed table is keyed by the original primop, and fixes input rep,
-- result rep and low-bit mask together. It admits exactly one closed,
-- reentrant, lifted top-level unary worker whose only operand is the exact
-- full local formal identity. No supplied width, relabeled op, conversion
-- chain, literal, capture, call, case or let is inferred or accepted.
--
-- The pinned primops declarations define these six directions in
-- primops/vendor/primops.txt.pp:335-336,445-446,555-556. The existing
-- jvm64 word bank carries each through LONG. We reuse only plan v1.1's
-- OLdcLong/OLAnd to explicitly mask and re-establish unsigned zero extension,
-- including WordN# -> Word#. No IR, carrier, opcode, ABI or runtime changes.
module SizedWordCast (projectSizedWordCastPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

data CastRow = CastRow
  { castInputRep :: String
  , castOutputRep :: String
  , castMask :: Integer
  }

castRow :: String -> Maybe CastRow
castRow name = lookup name
  [ ("word8ToWord#", CastRow "word8" "word" 255)
  , ("word16ToWord#", CastRow "word16" "word" 65535)
  , ("word32ToWord#", CastRow "word32" "word" 4294967295)
  , ("wordToWord8#", CastRow "word" "word8" 255)
  , ("wordToWord16#", CastRow "word" "word16" 65535)
  , ("wordToWord32#", CastRow "word" "word32" 4294967295)
  ]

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
canonicalOrd "0" = True
canonicalOrd digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalOrd [] = False

-- Gate.readIdent is intentionally shallow; this closes the accepted identity
-- schema before full Ident equality is used. Value namespace has no parent.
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
formal inputRep value = do
  fields <- exactObject "formal" ["id", "reps"] value
  singleRep inputRep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing && identNs ident == Just "v")
    (Left "formal.id is not an ordinal-bearing local value identity")
  Right ident

-- | Project one original sized Word primop. Width and reps come only from the
-- original op in the selected document; the caller supplies no family label.
projectSizedWordCastPlan :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectSizedWordCastPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmissionV11 worker docHash sourceHash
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
      && identNs binderIdent == Just (wwNs want))
    (Left "binding full qualified identity differs")
  binderReps <- items "reps" binder
  unless (binderReps == [JStr "lifted"])
    (Left "top-level closure binder reps must be [lifted]")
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
  operationValue <- field "op" body
  operation <- exactObject "rhs.body.op" ["k", "name"] operationValue
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "operation kind is not primop")
  row <- maybe (Left ("operation is outside the sized Word cast table: " ++ opName)) Right
      (castRow opName)
  singleRep (castOutputRep row) "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal (castInputRep row) only
    _ -> Left "worker arity is not exactly one matching primitive formal"
  singleRep (castOutputRep row) "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- exactObject "operand" ["var"] only
      field "var" operand >>= valueIdent "operand.var"
    _ -> Left "cast arity is not one"
  unless (variable == argument) (Left "operand.var is not the exact full formal identity")
  let code =
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLdcLong (castMask row), OLAnd, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
      plan = Plan worker method docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
