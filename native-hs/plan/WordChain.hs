-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission and whole-method lowering of one strict Word# chain.
--
-- Caller prerequisites: the pinned JSTG document has passed canonical JSON,
-- schema/header/semantic validation and input resource bounds. This is a
-- worker gate, not another document validator. Hashes are caller-provider
-- assertions over the actual document/source bytes, not semantic proofs.
-- MethodSpec supplies the existing compiler-resolved owner/entry label; the
-- unchanged Java bridge still checks that actual emission target exactly.
--
-- Select exactly one qualified top-level closed, reentrant two-Word# worker.
-- Its body is ONE primitive-Word# DEFAULT case: an arithmetic scrutinee, one
-- fresh local case binder, no alternative binders, and a direct arithmetic
-- tail. Both operations are plusWord#, minusWord# or timesWord#. The case
-- binder is not in scope in the scrutinee. Haskell emits the strict
-- intermediate store before the tail, all physical slots and Fiber.w
-- transfers, and Abi.RETURN (=2). No calls, additional cases, lets,
-- captures, reference-bank mutations or safepoints are introduced. PlanModel
-- validates the complete bounded method. Word# uses the 64-bit word bank;
-- long add/sub/mul preserve its low 64 bits, exactly as the direct Word#
-- worker lane. Unsigned literals use the existing number/word vocabulary and
-- encode the exact bit pattern on the signed-int64 OLdcLong wire.
module WordChain (projectChainWordPlan, object, field, fieldsMap, assemble, exactKeys, slotEnv, lookupSlot) where

import Control.Monad (unless)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Jstg.Gate (Ident (..), checkUpdateReentrant, readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel hiding (exactKeys)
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

exactKeys :: String -> [String] -> Fields -> Either String ()
exactKeys site names fields =
  unless (Set.size (Set.fromList (map fst fields)) == length fields
      && length names == length fields
      && Set.fromList (map fst fields) `Set.isSubsetOf` Set.fromList names)
    (Left (site ++ ": unsupported or missing keys"))

wordRep :: String -> Fields -> Either String ()
wordRep name fields = do
  reps <- items name fields
  unless (reps == [JStr "word"]) (Left (name ++ ": expected exactly [word]"))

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

localBinder :: String -> JVal -> Either String Ident
localBinder site value = do
  fields <- object site value
  wordRep "reps" fields
  ident <- field "id" fields >>= valueIdent (site ++ ".id")
  unless (identUnit ident == Nothing && identModule ident == Nothing
      && identOrd ident /= Nothing) (Left (site ++ ".id is not an ordinal-bearing local identity"))
  Right ident

-- | Total: explicit strict recursion over already-validated canonical
-- decimal digits. The accumulator is 'seq'-forced at every step, so no
-- lazy thunk chain and no partial Prelude fold remain.
decimalValue :: String -> Integer
decimalValue = go 0
  where
    go :: Integer -> String -> Integer
    go n [] = n
    go n (c : rest) = let n' = n * 10 + toInteger (ord c - ord '0') in n' `seq` go n' rest

-- Parse only bounded canonical unsigned ASCII decimal, then encode the
-- exact bit pattern as the existing signed-int64 OLdcLong wire vocabulary.
wordLiteral :: JVal -> Either String Integer
wordLiteral value = do
  literalFields <- object "operand.lit" value
  exactKeys "operand.lit" ["l", "type", "value"] literalFields
  tag <- text "l" literalFields
  rep <- text "type" literalFields
  unless (tag == "number" && rep == "word") (Left "literal is not number/word")
  digits <- text "value" literalFields
  unless (length digits <= 20 && canonical digits)
    (Left "word literal is not bounded canonical unsigned ASCII decimal")
  let number = decimalValue digits
  unless (number <= 18446744073709551615) (Left "word literal exceeds 2^64-1")
  Right (if number <= 9223372036854775807 then number else number - 18446744073709551616)
  where
    canonical "0" = True
    canonical (first : rest) = first >= '1' && first <= '9' && all asciiDigit rest
    canonical [] = False

-- | Slot environment keyed by the complete identity rendering: an
-- @O(log N)@ 'Map' probe instead of a repeated association-list scan
-- (See Note [B3 Plan Word Arith Perf]). 'Ident' has no 'Ord' instance,
-- so the derived 'Show' rendering (injective) serves as the key.
slotEnv :: [(Ident, Int)] -> Map.Map String Int
slotEnv = Map.fromList . map (\(ident, slot) -> (show ident, slot))

lookupSlot :: [(Ident, Int)] -> Ident -> Maybe Int
lookupSlot environment ident = Map.lookup (show ident) (slotEnv environment)

-- Each operand is a leaf. In particular a same-short-name reference with
-- an added/dropped/changed unit, module, entity, namespace or ordinal refuses.
operand :: [(Ident, Int)] -> JVal -> Either String [Op]
operand environment value = do
  fields <- object "operand" value
  case fields of
    [("var", variable)] -> do
      ident <- valueIdent "operand.var" variable
      case lookupSlot environment ident of
        Just slot -> Right [OLLoad slot]
        Nothing -> Left "operand.var is not an exact in-scope identity"
    [("lit", literal)] -> do
      number <- wordLiteral literal
      Right [OLdcLong number]
    _ -> Left "operand must contain exactly one var or lit"

-- | Pure source admission plus physical emission. Production arguments are
-- w[0]/w[1], with the result in w[0]; MethodSpec cannot remap these banks.
projectChainWordPlan :: WantedWorker -> MethodSpec -> String -> String -> JVal -> Either String Plan
projectChainWordPlan want method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit want) (wwModule want) (wwName want) (wwNs want)
  admission <- emitAdmission worker docHash sourceHash
  unless (wwNs want == "v") (Left "wanted namespace is not v")
  unless (msBankX method == 0 && msBankY method == 1)
    (Left "two-Word# argument banks must be exactly (0,1)")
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
  wordRep "type_reps" rhs
  args <- items "args" rhs
  formals <- case args of
    [a, b] -> do
      first <- localBinder "formal" a
      second <- localBinder "formal" b
      unless (first /= second) (Left "worker has duplicate formal identities")
      Right (first, second)
    _ -> Left "worker arity is not exactly two Word# formals"
  body <- field "body" rhs >>= object "rhs.body"
  tag <- text "e" body
  unless (tag == "case") (Left ("worker body is not the one strict case: " ++ tag))
  let environment = [(fst formals, 2), (snd formals, 4)]
  scrutinee <- field "scrut" body >>= arithmetic environment
  caseBinder <- field "binder" body >>= localBinder "case binder"
  unless (caseBinder /= fst formals && caseBinder /= snd formals)
    (Left "case binder is not fresh relative to the formals")
  altType <- field "alt_type" body >>= object "case alt_type"
  altTag <- text "t" altType
  altRep <- text "rep" altType
  unless (altTag == "prim" && altRep == "word")
    (Left "case alt_type is not primitive word")
  alternatives <- items "alts" body
  tailValue <- case alternatives of
    [only] -> do
      alternative <- object "case alternative" only
      constructor <- field "con" alternative >>= object "case alternative.con"
      exactKeys "case alternative.con" ["c"] constructor
      conTag <- text "c" constructor
      unless (conTag == "default") (Left "case alternative is not DEFAULT")
      binders <- items "binders" alternative
      unless (null binders) (Left "DEFAULT alternative binds variables")
      field "rhs" alternative
    _ -> Left "case must have exactly one DEFAULT alternative"
  -- Deliberately expose the fresh binder ONLY to the tail. The emitted
  -- lstore6 below also precedes every possible tail load of that binding.
  tailCode <- arithmetic ((caseBinder, 6) : environment) tailValue
  let readBank index target =
        [OALoad 1, OGetField, OLdcInt index, OLALoad, OLStore target]
      code = assemble
        [ [OLabel "entry" [0, 1]]
        , readBank 0 2
        , readBank 1 4
        , scrutinee
        , [OLStore 6]
        , tailCode
        , [OLStore 8]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 8, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong, SlotDecl 8 2 TyLong]
        code admission
  validatePlan plan
  Right plan

-- Each source operation leaves exactly one long on the JVM operand stack.
-- No substitution duplicates or reorders the strict intermediate computation.
arithmetic :: [(Ident, Int)] -> JVal -> Either String [Op]
arithmetic environment value = do
  body <- object "arithmetic operation" value
  tag <- text "e" body
  unless (tag == "op") (Left ("arithmetic body is not a direct op: " ++ tag))
  operation <- field "op" body >>= object "arithmetic operation.op"
  opKind <- text "k" operation
  opName <- text "name" operation
  physical <- case (opKind, opName) of
    ("primop", "plusWord#") -> Right OLAdd
    ("primop", "minusWord#") -> Right OLSub
    ("primop", "timesWord#") -> Right OLMul
    _ -> Left ("operation is not Word# plusWord#/minusWord#/timesWord#: " ++ opKind ++ " " ++ opName)
  wordRep "result_reps" body
  values <- items "args" body
  loads <- case values of
    [a, b] -> assemble <$> sequence [operand environment a, operand environment b]
    _ -> Left "binary operation arity is not two"
  Right (assemble [loads, [physical]])
