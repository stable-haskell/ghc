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

canonicalLabel :: String -> Bool
-- | Canonical bounded-int32 spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalLabel "0" = True
canonicalLabel digits@(first : rest)
  | first < '1' || first > '9' = False
  | otherwise = go 1 rest
  where
    go :: Int -> String -> Bool
    go count [] = count <= 10 && (count < 10 || digits <= "2147483647")
    go count (c : cs)
      | not (asciiDigit c) = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) cs
canonicalLabel [] = False

modulePath :: String -> String
modulePath = map (\c -> if c == '.' then '/' else c)

-- Gate.readIdent is intentionally shallow. Close the value identity schema
-- before relying on its full Eq instance for selection and operand matching.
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
    Just (JNum ordinal) | canonicalOrdinal ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (unitCell, moduleCell) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

canonicalOrdinal :: String -> Bool
-- | Canonical bounded-int32 ordinal in one strict pass, mirroring
-- 'canonicalLabel' above
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalOrdinal "0" = True
canonicalOrdinal digits@(first : rest)
  | first < '1' || first > '9' = False
  | otherwise = go 1 rest
  where
    go :: Int -> String -> Bool
    go count [] = count <= 10 && (count < 10 || digits <= "2147483647")
    go count (c : cs)
      | not (asciiDigit c) = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) cs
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
