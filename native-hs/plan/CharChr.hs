-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Direct unary chr# projection through the existing whole-method IR.
--
-- This admits only a fresh captured closed reentrant Int# -> Char# worker
-- whose body is exactly chr# of its full formal identity. Int# and Char#
-- share the physical long lane on the pinned jvm64 profile. This plan copies
-- all bits; it does not range-check or establish portable semantics for an
-- out-of-range Char# value. Fresh pinned capture remains a prerequisite.
-- Pins: GHC compiler/GHC/Builtin/primops.txt.pp:841 and
-- compiler/GHC/StgToCmm/Prim.hs:1162; JVM Primops.java:638-644 and
-- IntFamily.java:123. The safe GHC Char constructor has its own range guard
-- in libraries/ghc-internal/src/GHC/Internal/Char.hs:17-21.
module CharChr (projectChrPlan) where

import Control.Monad (unless)
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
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

canonicalLabel :: String -> Bool
canonicalLabel "0" = True
canonicalLabel digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalLabel [] = False

modulePath :: String -> String
modulePath = map (\c -> if c == '.' then '/' else c)

-- Gate.readIdent is intentionally shallow. Close the value identity schema
-- before relying on its full Eq instance for selection and operand matching.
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
    Just (JNum ordinal) | canonicalOrdinal ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (lookup "unit" fields, lookup "module" fields) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

canonicalOrdinal :: String -> Bool
canonicalOrdinal "0" = True
canonicalOrdinal digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalOrdinal [] = False

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  singleRep "int" "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- | Admit one direct unary chr# worker. Banks are fixed X0/Y1 by the shared
-- MethodSpec law (Y is unused for this unary shape), and the method owner is
-- derived from the complete unit/module identity.
projectChrPlan
  :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectChrPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "unary method banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/" ++ modulePath (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  case msName method of
    'b' : digits | canonicalLabel digits -> Right ()
    _ -> Left "method name is not canonical b<label> within int32"
  _ <- object "document" doc
  entry <- selectTopWorker (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted) doc
  entryFields <- object "binding" entry
  binder <- field "binder" entryFields >>= object "binding.binder"
  binderIdent <- field "id" binder >>= valueIdent "binding.binder.id"
  unless (identUnit binderIdent == Just (wwUnit wanted)
      && identModule binderIdent == Just (wwModule wanted)
      && identName binderIdent == Just (wwName wanted)
      && identNs binderIdent == Just (wwNs wanted)) (Left "binding full qualified identity differs")
  singleRep "lifted" "reps" binder
  case lookup "exported" binder of
    Just (JBool _) -> Right ()
    _ -> Left "top-level binder lacks its boolean exported field"
  rhsValue <- field "rhs" entryFields
  rhs <- object "rhs" rhsValue
  unless (text "kind" rhs == Right "closure") (Left "rhs.kind is not closure")
  unless (lookup "dead_end" rhs == Nothing) (Left "dead_end closure is outside the direct chr# shape")
  checkUpdateReentrant rhsValue
  ccs <- text "ccs" rhs
  unless (ccs == "current" || ccs == "dont-care")
    (Left "worker cost centre is not a supported nonprofiling envelope")
  free <- items "free" rhs
  unless (null free) (Left "worker has free variables")
  singleRep "word" "type_reps" rhs
  args <- items "args" rhs
  argument <- case args of
    [only] -> formal only
    _ -> Left "worker arity is not exactly one Int# formal"
  body <- field "body" rhs >>= object "rhs.body"
  unless (text "e" body == Right "op") (Left "worker body is not a direct op")
  operation <- field "op" body >>= object "rhs.body.op"
  unless (text "k" operation == Right "primop" && text "name" operation == Right "chr#")
    (Left "operation is not direct chr#")
  singleRep "word" "result_reps" body
  values <- items "args" body
  variable <- case values of
    [only] -> do
      operand <- object "operand" only
      case operand of
        [("var", ident)] -> valueIdent "operand.var" ident
        _ -> Left "chr# operand must contain exactly one var"
    _ -> Left "chr# arity is not one"
  unless (variable == argument) (Left "chr# operand is not the exact formal identity")
  let plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        [ OLabel "entry" [0, 1]
        , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
        , OLLoad 2, OLStore 4
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
        ] admission
  validatePlan plan
  Right plan
