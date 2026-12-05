-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native unsigned Word64# order-case: case over ltWord64#/leWord64#/gtWord64#/geWord64#.
--
-- Caller prerequisites: full pinned canonical/schema/header/semantic document
-- validation, strict UTF-8 and input caps. Hashes are unchanged caller-provider
-- assertions, not cryptographic or semantic proofs. This is not a validator.
--
-- Exact closed reentrant top[lifted] two-word64 worker whose body is ONE case on
-- a direct unsigned comparison primop over the two formals (result_reps [int],
-- primitive-int case binder, alt_type prim int, exactly one 1# arm and the
-- DEFAULT arm in either order) with two direct Word64# arithmetic tails
-- (plusWord64#/subWord64#/timesWord64# over formal vars or canonical word64
-- literals, result word64). The worker result is a single Word64# (type_reps
-- [word64]). The Int# case binder is never a Word64# operand: any binder use
-- outside the case header refuses, and no rep is ever relabeled. Comparisons
-- are scrutinees, arithmetic belongs in arms; an arithmetic scrutinee refuses.
--
-- Pinned GHC source 2c2ebfa8 compiler/GHC/Builtin/primops.txt.pp rows
-- 700-705 declare the six two-arg/result[int] Word64# comparison primops;
-- only the four ORDERED comparisons are admitted here. Equality primops
-- (eqWord64#/neWord64#) are deliberately NOT admitted: this family is the
-- unsigned order-case projector only. Unsupported shapes refuse without
-- emission. The actual envelope must be demonstrated by fresh capture
-- before admission is claimed; fixture capture is UNRUN.
--
-- Order normalization mirrors the Word sibling: LE(x,y) T/E becomes
-- LT(y,x) E/T and GE(x,y) T/E becomes LT(x,y) E/T; the single emitted
-- spine is biased lcmp + iflt with the taken arm at l_then. Bias adds
-- -2^63 (wrapped) to BOTH words, rotating unsigned order onto signed
-- order; it is not a subtraction of the operands. Emission reuses the
-- existing v1 carrier vocabulary (the Word64Predicate lane already emits
-- the same bias+lcmp spine under v1), so no v1.1 gate is required.
--
-- Slots/banks/RETURN reuse the existing predicate/arithmetic pattern
-- (w[0]/w[1] in, w[0] out, explicit Abi RETURN 2); no new carrier, op,
-- bank, or shared-op change. MethodSpec cannot remap banks.
module Word64OrderCase (projectWord64OrderCasePlan, object, field, fieldsMap, assemble) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import T1Encoder (selectTopWorker)

type Fields = [(String, JVal)]

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 replaces the quadratic admission idioms shared by the
-- Word#/Word8#/Word16#/Word32#/Word64# plan projectors with single-pass
-- @O(N log N)@ builders: 'object' detects duplicate keys with a strict
-- 'Set' probe instead of @nub@, 'field' resolves keys through a strict
-- 'Map' instead of repeated linear 'lookup' scans, identity and exact-key
-- membership uses 'Set' subset probes instead of @`elem`@ filters, closed
-- primop tables resolve through a 'Map', and operand/code fragments combine
-- with 'assemble' (each element consed once, left-to-right) instead of
-- per-node @(++)@. Outputs and refusal verdicts are byte-identical.
fieldsMap :: Fields -> Map.Map String JVal
fieldsMap = Map.fromList

-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

-- | Closed identity attribute names (See Note [B3 Plan Word Arith Perf]).
allowedIdentityKeys :: Set.Set String
allowedIdentityKeys = Set.fromList ["entity", "module", "name", "ns", "unit", "ord"]

object :: String -> JVal -> Either String Fields
object site (JObj fields)
  | Set.size (Set.fromList (map fst fields)) == length fields = Right fields
  | otherwise = Left (site ++ ": duplicate object key")
object site _ = Left (site ++ ": expected object")

field :: String -> Fields -> Either String JVal
field name fields = maybe (Left ("missing field: " ++ name)) Right (Map.lookup name (fieldsMap fields))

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

expectReps :: String -> String -> Fields -> Either String ()
expectReps expected name fields = do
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
  let table = fieldsMap fields
  unless (Set.fromList (map fst fields) `Set.isSubsetOf` allowedIdentityKeys)
    (Left (site ++ ": unsupported identity field"))
  entity <- text "entity" fields
  name <- text "name" fields
  namespace <- text "ns" fields
  unless (entity == "binding" && namespace == "v" && not (null name))
    (Left (site ++ ": expected named value-binding identity"))
  case Map.lookup "ord" table of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalOrd ordinal -> Right ()
    _ -> Left (site ++ ": ord is not a canonical bounded JSON integer")
  case (Map.lookup "unit" table, Map.lookup "module" table) of
    (Nothing, Nothing) -> Right ()
    (Just (JStr unit), Just (JStr modul)) | not (null unit) && not (null modul) -> Right ()
    _ -> Left (site ++ ": partial or malformed qualified identity")
  readIdent site value

formal :: JVal -> Either String Ident
formal value = do
  fields <- object "formal" value
  expectReps "word64" "reps" fields
  ident <- field "id" fields >>= valueIdent "formal.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "formal.id is not an ordinal-bearing local identity")
  Right ident

-- The comparison case binder is primitive Int#, never Word64#: a local
-- ordinal-bearing identity with [int] reps, fresh against both formals.
caseBinder :: JVal -> Either String Ident
caseBinder value = do
  fields <- object "case.binder" value
  expectReps "int" "reps" fields
  ident <- field "id" fields >>= valueIdent "case.binder.id"
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left "case.binder.id is not an ordinal-bearing local identity")
  Right ident

-- Parse only bounded canonical unsigned ASCII decimal, then encode the
-- exact bit pattern as the existing signed-int64 OLdcLong wire vocabulary.
word64Literal :: JVal -> Either String Integer
word64Literal value = do
  fields <- object "operand.lit" value
  unless (Set.size (Set.fromList (map fst fields)) == 3
      && Set.fromList (map fst fields) `Set.isSubsetOf` Set.fromList ["l", "type", "value"])
    (Left "word64 literal must have exactly l/type/value keys")
  tag <- text "l" fields
  rep <- text "type" fields
  unless (tag == "number" && rep == "word64") (Left "literal is not number/word64")
  digits <- text "value" fields
  unless (length digits <= 20 && canonical digits)
    (Left "word64 literal is not bounded canonical unsigned ASCII decimal")
  let number = parseDigits digits
  unless (number <= 18446744073709551615) (Left "word64 literal exceeds 2^64-1")
  Right (if number <= 9223372036854775807 then number else number - 18446744073709551616)
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False
    parseDigits = go 0
      where
        go n [] = n
        go n (c : cs) = go (n * 10 + toInteger (ord c - ord '0')) cs

-- Each scrutinee operand is a formal leaf. In particular a same-short-name
-- reference with an added/dropped/changed unit, module, entity, namespace
-- or ordinal refuses, and word64 literals refuse here: the comparison reads
-- the two formals, in either order, possibly twice.
scrutOperand :: (Ident, Ident) -> JVal -> Either String [Op]
scrutOperand (first, second) value = do
  fields <- object "scrutinee operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "scrutinee operand.var" variable
      if ident == first then Right [OLLoad 2]
        else if ident == second then Right [OLLoad 4]
        else Left "scrutinee operand is not either exact formal identity"
    _ -> Left "scrutinee operand must contain exactly one formal var"

-- Project the comparison scrutinee to biased condition loads in lcmp order
-- plus whether the source 1# arm is the branch-taken arm. LE(x,y) T/E
-- becomes LT(y,x) E/T and GE(x,y) T/E becomes LT(x,y) E/T, so emission is
-- always a single lcmp + iflt spine. Equality primops are not order and
-- refuse; non-primop, arithmetic, and non-comparison ops refuse.
scrutinee :: (Ident, Ident) -> JVal -> Either String ([Op], [Op], Bool)
scrutinee formals value = do
  fields <- object "rhs.body.scrut" value
  tag <- text "e" fields
  unless (tag == "op") (Left ("scrutinee is not an op: " ++ tag))
  operation <- field "op" fields >>= object "rhs.body.scrut.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  (swap, takenThen) <- case (opKind, opName) of
    ("primop", "ltWord64#") -> Right (False, True)
    ("primop", "gtWord64#") -> Right (True, True)
    ("primop", "leWord64#") -> Right (True, False)
    ("primop", "geWord64#") -> Right (False, False)
    _ -> Left ("scrutinee is not an admitted unsigned order primop: " ++ opKind ++ " " ++ opName)
  values <- items "args" fields
  (left, right) <- case values of
    [a, b] -> do
      l <- scrutOperand formals a
      r <- scrutOperand formals b
      Right (l, r)
    _ -> Left "scrutinee arity is not two"
  expectReps "int" "result_reps" fields
  if swap then Right (right, left, takenThen) else Right (left, right, takenThen)

-- Split the alternative list into the 1# (THEN) and __DEFAULT__ (ELSE)
-- right-hand sides. Exactly one of each is required, in either order.
splitAlts :: [JVal] -> Either String (JVal, JVal)
splitAlts alts = do
  tagged <- mapM tagAlt alts
  let thens = [rhs | (isThen, rhs) <- tagged, isThen]
      elses = [rhs | (isThen, rhs) <- tagged, not isThen]
  case (thens, elses) of
    ([thenRhs], [elseRhs]) -> Right (thenRhs, elseRhs)
    _ -> Left "case alts are not exactly one 1# arm and the DEFAULT arm"

-- Tag one alternative: True for the int 1# literal arm, False for
-- __DEFAULT__. Data-constructor, word64-typed, and other literal tags refuse.
tagAlt :: JVal -> Either String (Bool, JVal)
tagAlt value = do
  fields <- object "rhs.body.alts[]" value
  conValue <- field "con" fields
  conFields <- object "rhs.body.alts[].con" conValue
  conTag <- text "c" conFields
  binders <- items "binders" fields
  unless (null binders) (Left "alt binds variables: not admitted")
  rhsValue <- field "rhs" fields
  case conTag of
    "lit" -> do
      litValue <- field "lit" conFields
      litFields <- object "rhs.body.alts[].con.lit" litValue
      ltag <- text "l" litFields
      ltype <- text "type" litFields
      lvalue <- text "value" litFields
      if ltag == "number" && ltype == "int" && lvalue == "1"
        then Right (True, rhsValue)
        else Left ("alt tag is not int literal 1: " ++ ltag ++ "/" ++ ltype ++ "/" ++ lvalue)
    "default" -> Right (False, rhsValue)
    _ -> Left ("alt con is not lit/default: " ++ conTag)

-- Project one direct Word64# arithmetic tail: plusWord64#/subWord64#/
-- timesWord64# over two leaves, each an exact formal or a canonical word64
-- literal, with a word64 result. The Int# case binder is refused as an
-- operand here, never coerced. Bare variables, bare literals, calls,
-- cases, lets, ticks, and any other arm shape refuse: tails are direct only.
armCode :: (Ident, Ident) -> Ident -> JVal -> Either String [Op]
armCode (first, second) binder value = do
  fields <- object "arm" value
  tag <- text "e" fields
  unless (tag == "op") (Left ("arm is not a direct op: " ++ tag))
  operation <- field "op" fields >>= object "arm.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusWord64#") -> Right OLAdd
    ("primop", "subWord64#") -> Right OLSub
    ("primop", "timesWord64#") -> Right OLMul
    _ -> Left ("arm op is not plusWord64#/subWord64#/timesWord64#: " ++ opKind ++ " " ++ opName)
  expectReps "word64" "result_reps" fields
  values <- items "args" fields
  loads <- case values of
    [a, b] -> assemble <$> sequence [armLeaf a, armLeaf b]
    _ -> Left "arm arity is not two"
  Right (assemble [loads, [physical, OLStore 6]])
  where
    armLeaf leaf = do
      leafFields <- object "arm operand" leaf
      case leafFields of
        [("var", variable)] -> do
          ident <- valueIdent "arm operand.var" variable
          if ident == binder
            then Left "arm operand uses the Int# case binder as a Word64# operand"
            else if ident == first then Right [OLLoad 2]
            else if ident == second then Right [OLLoad 4]
            else Left "arm operand is not either exact formal identity"
        [("lit", literal)] -> do
          number <- word64Literal literal
          Right [OLdcLong number]
        _ -> Left "arm operand must contain exactly one formal var or word64 lit"

-- | Pure source admission plus physical emission. Production arguments are
-- w[0]/w[1], with the result in w[0]; MethodSpec cannot remap these banks.
projectWord64OrderCasePlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectWord64OrderCasePlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Word64# argument banks must be exactly (0,1)")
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
  expectReps "word64" "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- formal a
      second <- formal b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Word64# formals"
  body <- field "body" rhs >>= object "rhs.body"
  bodyTag <- text "e" body
  unless (bodyTag == "case") (Left ("worker body is not a comparison case: " ++ bodyTag))
  scrutValue <- field "scrut" body
  (condFirst, condSecond, takenThen) <- scrutinee formals scrutValue
  binderValue <- field "binder" body
  caseId <- caseBinder binderValue
  unless (caseId /= fst formals && caseId /= snd formals)
    (Left "case binder duplicates a formal")
  altType <- field "alt_type" body >>= object "rhs.body.alt_type"
  altT <- text "t" altType
  altRep <- text "rep" altType
  unless (altT == "prim" && altRep == "int") (Left "case alt_type is not prim Int#")
  altValues <- items "alts" body
  (thenRhs, elseRhs) <- splitAlts altValues
  thenOps <- armCode formals caseId thenRhs
  elseOps <- armCode formals caseId elseRhs
  let (takenOps, fallOps) = if takenThen then (thenOps, elseOps) else (elseOps, thenOps)
      readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      -- Physical long wrap is intentional: adding this bias preserves every
      -- bit and changes signed order to unsigned order, including the
      -- high-bit seam. It is applied to BOTH condition words, never as a
      -- subtraction of the operands.
      biased loads = assemble
        [ loads
        , [OLdcLong (-9223372036854775808), OLAdd]
        ]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , biased condFirst
        , biased condSecond
        , [OLCmp, OIflt "l_then"]
        , fallOps
        , [OGoto "l_join", OLabel "l_then" [0, 1, 2, 4]]
        , takenOps
        , [OLabel "l_join" [0, 1, 2, 4, 6]]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
