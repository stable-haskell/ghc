-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unary Char# predicate with exactly one code-point literal.
--
-- Caller prerequisites: pinned jvm64 canonical/schema/header/semantic
-- validation, bounded original inputs, established raw source/document hashes
-- and the exact compiler-recorded MethodSpec. Parent routing enforces the
-- canonical two-bank shape.
-- Exact closed/reentrant qualified top[lifted], ONE ordinal local [word]
-- formal, [int] closure/op result, direct ORIGINAL
-- eqChar#/neChar#/ltChar#/leChar#/gtChar#/geChar# with exactly one sole
-- full-formal var and one canonical JSTG char literal, either operand
-- position. Source order is preserved, including literal-first
-- comparisons. The canonical decimal code point becomes the identical
-- non-negative OLdcLong. Both-var, both-literal, two-formal wrappers,
-- captures, calls/cases/other reps refuse. All six Char# comparison
-- primops admit in this literal lane.
--
-- Equality reuses the existing unbiased lcmp+ifeq mapping (neChar# the
-- same mapping with inverted taken/fall arms); ltChar#/leChar#/gtChar#/
-- geChar# reuse the existing v1 unsigned-order sign mapping (wrapped bias
-- addition of -2^63 on BOTH sides, then the existing less-than branch),
-- with the parent lane's taken/fall polarity and operand bias order:
-- lt/ge compare biased left against biased right, gt/le biased right
-- against biased left. Char values are non-negative code points, so
-- biased signed lcmp agrees with unsigned order on this lane. Result arms
-- contain LONG 0/1, since Int# occupies a Fiber word lane. Existing LONG
-- slots 2/4, bank0 traffic and RETURN2 only; no new IR/opcode/ABI/Java/
-- shared seam.
--
-- PROOF OBLIGATION (first deliverable gate): the actual one-formal
-- direct-literal predicate envelope must be demonstrated by fresh pinned
-- capture of fixtures/charliteral/Main.hs before admission is claimed.
-- That capture, native output and planned-JAR checks are UNRUN; synthetic
-- documents below are refusal/admission models, never producer evidence.
-- Abandon shapes GHC does not emit; no synthetic qualification.
--
-- Disjointness from the parent CharPredicate lane: that lane admits two
-- formal vars only and refuses every literal operand, while this lane
-- requires exactly one formal var and one char literal. No document
-- admits in both lanes.
module CharPredicateLiteral (projectCharPredicateLiteralPlan) where

import Control.Monad (unless)
import Data.Char (ord)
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

wordRep :: String -> Fields -> Either String ()
wordRep name fields = do
  reps <- items name fields
  unless (reps == [JStr "word"]) (Left (name ++ ": expected exactly [word]"))

intRep :: String -> Fields -> Either String ()
intRep name fields = do
  reps <- items name fields
  unless (reps == [JStr "int"]) (Left (name ++ ": expected exactly [int]"))

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

canonicalOrd :: String -> Bool
-- | Canonical bounded-int32 spelling in one strict pass: at most eleven
-- characters are examined, with the same verdicts as the old
-- @length@/@all@/lexicographic multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
canonicalOrd "0" = True
canonicalOrd digits@(first : rest)
  | first < '1' || first > '9' = False
  | otherwise = go 1 rest
  where
    go :: Int -> String -> Bool
    go count [] = count <= 10 && (count < 10 || digits <= "2147483647")
    go count (c : cs)
      | not (asciiDigit c) = False
      | count + 1 > 10 = False
      | otherwise = go (count + 1) cs
canonicalOrd [] = False

-- Close the identity shape before using Gate.Ident's full six-field Eq.
-- Qualified selections still use the existing unique top-level selector;
-- identities of formal and operand must agree in EVERY field.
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
    go bad entity name ns ordc unit modul [] = (bad, entity, name, ns, ordc, unit, modul)
    go bad entity name ns ordc unit modul ((key, val) : rest) =
      let bad' = bad || key `Set.notMember` identityKeys
      in case key of
        "entity" -> go bad' (Just val) name ns ordc unit modul rest
        "name" -> go bad' entity (Just val) ns ordc unit modul rest
        "ns" -> go bad' entity name (Just val) ordc unit modul rest
        "ord" -> go bad' entity name ns (Just val) unit modul rest
        "unit" -> go bad' entity name ns ordc (Just val) modul rest
        "module" -> go bad' entity name ns ordc unit (Just val) rest
        _ -> go bad' entity name ns ordc unit modul rest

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
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (unitCell, moduleCell) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  wordRep "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- Accept only the REAL JSTG char literal kind: exactly l/value keys with
-- l == "char" and a canonical decimal Unicode code-point spelling (Ast
-- checks decimal spelling only). The scalar range is enforced here:
-- 0..0x10FFFF excluding surrogates D800-DFFF. Number/word literals,
-- typed variants and out-of-range spellings refuse.
charLiteral :: JVal -> Either String Integer
-- | The literal object carries exactly the @l@/@value@ keys in either
-- order: keys are unique after 'object', so one shape probe replaces the
-- old @length@ plus @all elem@ scans
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
validLitKeys :: Fields -> Bool
validLitKeys [(first, _), (second, _)] =
  (first == "l" && second == "value") || (first == "value" && second == "l")
validLitKeys _ = False

-- | Bounded digit run in one strict pass: at most @bound@ characters are
-- examined, with the same verdicts as the old @length@\/@all@ multi-pass
-- (See Note [B3 Fp Char Plan Perf] in 'FpCompare').
boundedDigits :: Int -> Int -> String -> Bool
boundedDigits bound count [] = count <= bound
boundedDigits bound count (c : cs)
  | not (asciiDigit c) = False
  | count + 1 > bound = False
  | otherwise = boundedDigits bound (count + 1) cs

charLiteral value = do
  fields <- object "operand.lit" value
  unless (validLitKeys fields)
    (Left "char literal must have exactly l/value keys")
  tag <- text "l" fields
  unless (tag == "char") (Left "literal is not char")
  digits <- text "value" fields
  unless (canonical digits)
    (Left "char literal is not bounded canonical decimal")
  -- Total strict decimal parse: one explicit pass with no partial fold.
  let number = parseDecimal digits
      parseDecimal = go 0
      go n [] = n
      go n (c : cs) =
        let n' = n * 10 + toInteger (ord c - ord '0')
        in n' `seq` go n' cs
  unless (number <= 1114111) (Left "char literal exceeds max Unicode scalar 0x10FFFF")
  unless (number < 55296 || number > 57343) (Left "char literal is a surrogate code point")
  Right number
  where
    canonical "0" = True
    canonical (first : rest)
      | first < '1' || first > '9' = False
      | otherwise = boundedDigits 7 1 rest
    canonical [] = False

-- The flag records whether this leaf is a literal, without changing operand
-- order or widening the full-identity formal-variable gate.
operand :: Ident -> JVal -> Either String ([Op], Bool)
operand onlyFormal value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      if ident == onlyFormal then Right ([OLLoad 2], False)
        else Left "operand.var is not the sole exact formal identity"
    [("lit", literal)] -> do
      number <- charLiteral literal
      Right ([OLdcLong number], True)
    _ -> Left "operand must contain exactly one formal var or char lit"

-- | Pure admission plus physical emission. The sole input/result is w[0];
-- the MethodSpec retains the canonical two-bank char shape while only
-- bank0 is read. No document or source bytes are hashed
-- here: emitAdmission retains caller assertions, and validatePlan checks ABI.
projectCharPredicateLiteralPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectCharPredicateLiteralPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "char-predicate-literal banks must be exactly (0,1)")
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
  intRep "type_reps" rhs
  args <- items "args" rhs
  onlyFormal <- case args of
    [one] -> formal one
    _ -> Left "worker arity is not exactly one Char# formal"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "op") (Left ("worker body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "rhs.body.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  unless (opKind == "primop") (Left "predicate is not a primop")
  intRep "result_reps" body
  values <- items "args" body
  predicate <- case values of
    [a, b] -> do
      (left, leftLiteral) <- operand onlyFormal a
      (right, rightLiteral) <- operand onlyFormal b
      unless (leftLiteral /= rightLiteral)
        (Left "unary char-predicate body requires exactly one formal var and one literal")
      predicateCode opName left right
    _ -> Left "binary operation arity is not two"
  let -- Single-pass code assembly: one `concat` traversal instead
      -- of a left-nested `(++)` spine
      -- (See Note [B3 Plan Fp Mod Perf]).
      code = concat
        [ [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        , predicate
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- Normalize the SOURCE predicate, never the document: EQ uses the unbiased
-- equality branch (NE the same branch with inverted taken/fall arms); the
-- ordered four bias BOTH sides by wrapped addition of -2^63 first, which
-- rotates non-negative code points monotonically onto signed order, then
-- take the less-than arm with the parent lane's polarity and operand bias
-- order: LT/GE compare biased left against biased right, GT/LE biased
-- right against biased left. All six direct Char# comparisons admit here.
predicateCode :: String -> [Op] -> [Op] -> Either String [Op]
predicateCode name left right = case name of
  "eqChar#" -> Right (emit (left ++ right) OIfeq 1 0)
  "ltChar#" -> Right (emit (biased left ++ biased right) OIflt 1 0)
  "neChar#" -> Right (emit (left ++ right) OIfeq 0 1)
  "gtChar#" -> Right (emit (biased right ++ biased left) OIflt 1 0)
  "leChar#" -> Right (emit (biased right ++ biased left) OIflt 0 1)
  "geChar#" -> Right (emit (biased left ++ biased right) OIflt 0 1)
  _ -> Left ("operation is not a direct Char# predicate literal: " ++ name)
  where
    biased loads = loads ++ [OLdcLong (-9223372036854775808), OLAdd]
    emit :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
    emit loads branch taken fall = loads
      ++ [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 4
         , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2]
         , OLdcLong taken, OLStore 4
         , OLabel "predicate_join" [0, 1, 2, 4] ]
