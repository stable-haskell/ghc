-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused unary jvm64 Word64#/Word# cast admission and physical-bank checks.
-- Synthetic documents below are unit models, not frontend captures or native
-- oracles. Full document validation and established source/document hashes
-- belong to the caller. Fresh original-op fixture capture and native/JAR
-- remain owed. Strict build: pinned GHC -Wall -Werror, base only, existing
-- project -i paths.
module Main (main) where

import Control.Monad (foldM)
import Data.List (nub)
import Data.Word (Word64)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectNeqCasePlan, projectOrderCasePlan)
import IntPredicate (projectPredicatePlan)
import IntToInt64 (projectIntToInt64Plan)
import Int64ToInt (projectInt64ToIntPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Word64Cast (projectWord64ToWordPlan, projectWordToWord64Plan)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordComplement (projectWordComplementPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)

data Direction = Word64ToWord | WordToWord64 deriving (Eq, Show)

directions :: [Direction]
directions = [Word64ToWord, WordToWord64]

operationName, inputRep, outputRep, workerName :: Direction -> String
operationName Word64ToWord = "word64ToWord#"
operationName WordToWord64 = "wordToWord64#"
inputRep Word64ToWord = "word64"
inputRep WordToWord64 = "word"
outputRep Word64ToWord = "word"
outputRep WordToWord64 = "word64"
workerName Word64ToWord = "rawWord64ToWord"
workerName WordToWord64 = "rawWordToWord64"

wanted :: Direction -> WantedWorker
wanted direction = WantedWorker "main" "Main" (workerName direction) "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]

global, argument, operation, entry, base :: Direction -> JVal
global direction = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr (workerName direction)), ("ns", JStr "v"), ("unit", JStr "main")]
argument direction = JObj [("id", local), ("reps", JArr [JStr (inputRep direction)])]
operation direction = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr (operationName direction))]),
  ("result_reps", JArr [JStr (outputRep direction)])]
entry direction = JObj
  [("binder", JObj [("exported", JBool True), ("id", global direction), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument direction]),
      ("body", operation direction), ("type_reps", JArr [JStr (outputRep direction)])])]
base direction = JObj [("bindings", JArr [entry direction])]

data Step = Key String | Index Int

-- A wrong path leaves the positive model unchanged, so the negative fails.
alter :: [Step] -> (JVal -> JVal) -> JVal -> JVal
alter [] change value = change value
alter (Key name : rest) change (JObj fields) = JObj
  [(key, if key == name then alter rest change value else value) | (key, value) <- fields]
alter (Index index : rest) change (JArr values) = JArr
  [if i == index then alter rest change value else value | (i, value) <- zip [0 ..] values]
alter _ _ value = value

put :: String -> JVal -> JVal -> JVal
put name value (JObj fields) = JObj ((name, value) : filter ((/= name) . fst) fields)
put _ _ value = value

dropKey :: String -> JVal -> JVal
dropKey name (JObj fields) = JObj (filter ((/= name) . fst) fields)
dropKey _ value = value

duplicate :: String -> JVal -> JVal -> JVal
duplicate name value (JObj fields) = JObj ((name, value) : fields)
duplicate _ _ value = value

bindingPath, rhsPath, bodyPath, formalPath, operandPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
operandPath = bodyPath ++ [Key "args", Index 0]

projectWith :: Direction -> WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
projectWith Word64ToWord = projectWord64ToWordPlan
projectWith WordToWord64 = projectWordToWord64Plan

project :: Direction -> JVal -> Either String Plan
project direction = projectWith direction (wanted direction) method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: Direction -> JVal -> (Plan -> Bool) -> Bool
accepted direction doc predicate = case project direction doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: Direction -> [(String, Bool)]
positiveChecks direction =
  [ ("exact 15-op copy, no arithmetic or conversion", accepts original (\plan ->
      pCode plan == expectedCode && length (pCode plan) == 15))
  , ("physical slots and reserved ABI", accepts original (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved plan == exactReserved))
  , ("source document target and admission bindings", accepts original (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" (workerName direction) "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("encode decode validate", accepts original roundTrip)
  , ("key order irrelevant", accepts (reverseObjects original) roundTrip)
  , ("nonrecursive top bind group", accepts (group False) roundTrip)
  , ("recursive top bind group", accepts (group True) roundTrip)
  , ("consistent renamed local", accepts (changeLocal "name" (JStr "renamed")) roundTrip)
  , ("largest local ordinal", accepts (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , ("global ordinal retained for selection", accepts
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) original) roundTrip)
  ]
  where
    original = base direction
    accepts = accepted direction
    group recursive = JObj [("bindings", JArr [JObj [("kind", JStr "bind"),
      ("rec", JBool recursive), ("binds", JArr [entry direction])]])]
    changeLocal key value = alter (formalPath ++ [Key "id"]) (put key value)
      (alter (operandPath ++ [Key "var"]) (put key value) original)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- An independent interpreter of the exact physical traffic (not a cast op).
-- Bank1's sentinel must survive, and IRETURN must consume explicit RETURN2.
data StackValue = Fiber | WordBank | Small Integer | Wide Word64
  deriving (Eq, Show)
data Machine = Machine [StackValue] [(Int, Word64)] [(Integer, Word64)] Bool

sentinel :: Word64
sentinel = 0x76543210fedcba98

execute :: Plan -> Word64 -> Either String (Word64, Word64)
execute plan bits = do
  Machine stack _ bank returned <- foldM step (Machine [] [] [(0, bits), (1, sentinel)] False) (pCode plan)
  case (stack, lookup 0 bank, lookup 1 bank, returned) of
    ([], Just result, Just untouched, True) -> Right (result, untouched)
    _ -> Left "incomplete physical return"
  where
    step (Machine stack slots bank False) instruction = case (instruction, stack) of
      (OLabel "entry" [0, 1], []) -> Right (Machine stack slots bank False)
      (OALoad 1, _) -> Right (Machine (Fiber : stack) slots bank False)
      (OGetField, Fiber : rest) -> Right (Machine (WordBank : rest) slots bank False)
      (OLdcInt number, _) -> Right (Machine (Small number : stack) slots bank False)
      (OLALoad, Small index : WordBank : rest) -> case lookup index bank of
        Just value -> Right (Machine (Wide value : rest) slots bank False)
        Nothing -> Left "bank read out of range"
      (OLStore slot, Wide value : rest) ->
        Right (Machine rest ((slot, value) : filter ((/= slot) . fst) slots) bank False)
      (OLLoad slot, _) -> case lookup slot slots of
        Just value -> Right (Machine (Wide value : stack) slots bank False)
        Nothing -> Left "uninitialized physical slot"
      (OLAStore, Wide value : Small index : WordBank : rest) -> case lookup index bank of
        Just _ -> Right (Machine rest slots ((index, value) : filter ((/= index) . fst) bank) False)
        Nothing -> Left "bank write out of range"
      (OIReturn, [Small 2]) -> Right (Machine [] slots bank True)
      _ -> Left ("unexpected physical traffic: " ++ show instruction ++ " " ++ show stack)
    step _ _ = Left "instruction after return"

bitInputs :: [Word64]
bitInputs = nub ([0, 1, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210]
  ++ concat [[2 ^ bit, 2 ^ bit - 1] | bit <- [0 .. 63 :: Int]])

-- Both Word64# and Word# are unsigned 64-bit images on the jvm64 profile, so
-- reference and observed interpretations agree bit-for-bit with no conversion.
referenceResult :: Direction -> Word64 -> Integer
referenceResult _ bits = toInteger bits

observedResult :: Direction -> Word64 -> Integer
observedResult _ bits = toInteger bits

modelChecks :: Direction -> [(String, Bool)]
modelChecks direction =
  [("bank bits and interpretation " ++ show bits, accepted direction (base direction) (\plan ->
    case execute plan bits of
      Right (result, untouched) -> result == bits && untouched == sentinel
        && observedResult direction result == referenceResult direction bits
      Left _ -> False)) | bits <- bitInputs]

negativeDocuments :: Direction -> [(String, JVal)]
negativeDocuments direction =
  [ ("nonobject", JNull)
  , ("missing worker", JObj [("bindings", JArr [])])
  , ("nonarray bindings", JObj [("bindings", selected)])
  , ("nested is not top", JObj [("bindings", JArr [JObj [("body", selected)]])])
  , ("ambiguous exact worker", JObj [("bindings", JArr [selected, selected])])
  , ("ambiguous ordinal workers", JObj [("bindings", JArr [selected,
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) selected])])
  , ("duplicate document key", duplicate "bindings" (JArr []) original)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) original)
  , ("duplicate formal id", alter formalPath (duplicate "id" local) original)
  , ("duplicate operand identity key", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) original)
  , ("qualified formal", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) original)
  , ("nonordinal formal", alter (formalPath ++ [Key "id"]) (dropKey "ord") original)
  , ("no formal", alter rhsPath (put "args" (JArr [])) original)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argument direction, argument direction])) original)
  , ("capture", alter rhsPath (put "free" (JArr [local])) original)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) original)
  , ("no input rep", alter formalPath (put "reps" (JArr [])) original)
  , ("multiple input reps", alter formalPath (put "reps" (JArr [JStr (inputRep direction), JStr (inputRep direction)])) original)
  , ("no output rep", alter rhsPath (put "type_reps" (JArr [])) original)
  , ("multiple result reps", alter bodyPath (put "result_reps" (JArr [JStr (outputRep direction), JStr (outputRep direction)])) original)
  , ("no operand", alter bodyPath (put "args" (JArr [])) original)
  , ("two operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) original)
  , ("literal operand", alter operandPath (const literal) original)
  , ("literal plus variable", alter operandPath (put "lit" literal) original)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) original)
  , ("operand lacks ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") original)
  , ("duplicate operation name", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr (operationName direction))) original)
  , ("foreign operation", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
  , ("unlifted top binder", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr (inputRep direction)])) original)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) original)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) original)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) original)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("wrong formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) original)
      | rep <- filter (/= inputRep direction) ["lifted", "int", "word", "word64", "int64", "int8", "word8", "addr", "void"]]
  ++ [("wrong rhs result " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= outputRep direction) ["lifted", "int", "word", "word64", "int64", "void"]]
  ++ [("wrong op result " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= outputRep direction) ["lifted", "int", "word", "word64", "int64", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) original)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("wrong original operation " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) original)
      | name <- filter (/= operationName direction)
          ["word2Int#", "int2Word#", "+#", "-#", "*#", "not#", "negateInt#", "plusWord#", "intToWord64#", "word64ToInt#", "intToInt64#", "int64ToInt#", "chr#"]]
  ++ [("operand full identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"), ("parent", JStr "x")]]
  ++ [("formal identity " ++ key, alter (formalPath ++ [Key "id"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("parent", JStr "x")]]
  ++ [("top identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) original)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [("malformed ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) original)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  where
    original = base direction
    selected = entry direction
    literal = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr (inputRep direction)), ("value", JStr "0")])]

parameterChecks :: Direction -> [(String, Bool)]
parameterChecks direction =
  [("bad method name " ++ show name, refused (call (wanted direction) (method {mName = name}) docHash sourceHash))
      | name <- ["", "b", "b-1", "bnotdigits", "b\x0661", "b1\n"]]
  ++ [("bad owner", refused (call (wanted direction) (method {mOwner = "java/lang/Object"}) docHash sourceHash))
     ,("empty worker", refused (call ((wanted direction) {wwName = ""}) method docHash sourceHash))
     ,("wrong namespace", refused (call ((wanted direction) {wwNs = "d"}) method docHash sourceHash))
     ,("bad source hash", refused (call (wanted direction) method docHash "bad"))]
  ++ [("bad document hash " ++ show digest, refused (call (wanted direction) method digest sourceHash))
      | digest <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  where
    call want target digest source = projectWith direction want target digest source (base direction)

layoutChecks :: Direction -> [(String, Bool)]
layoutChecks direction = case project direction (base direction) of
  Left _ -> [("layout prerequisite", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , ("split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , ("upper half refuses", refused (validatePlan (plan {pCode = map (\instruction ->
        if instruction == OLLoad 2 then OLLoad 3 else instruction) (pCode plan)})))
    , ("uninitialized input refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , ("wrong slot type refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyInt, SlotDecl 4 2 TyLong]})))
    ]

-- Call each old projector directly: a future parent route gains these new
-- lanes, so routeWorker is deliberately not a cross-lane refusal oracle.
crossChecks :: Direction -> [(String, Bool)]
crossChecks direction =
  [ ("old LT refuses", refused (projectMvpWorker want binary docHash sourceHash doc))
  , ("old Eq refuses", refused (projectEqualWorker want binary docHash sourceHash doc))
  , ("old Arithmetic refuses", refused (projectArithmeticPlan want binary docHash sourceHash doc))
  , ("old Predicate refuses", refused (projectPredicatePlan want binary docHash sourceHash doc))
  , ("old Chain refuses", refused (projectChainPlan want binary docHash sourceHash doc))
  , ("old ChainThree refuses", refused (projectChainThreePlan want binary docHash sourceHash doc))
  , ("old OrderCase refuses", refused (projectOrderCasePlan want binary docHash sourceHash doc))
  , ("old NeqCase refuses", refused (projectNeqCasePlan want binary docHash sourceHash doc))
  , ("old Negate refuses", refused (projectNegatePlan want method docHash sourceHash doc))
  , ("old Word refuses", refused (projectWordPlan want binary docHash sourceHash doc))
  , ("old Complement refuses", refused (projectWordComplementPlan want method docHash sourceHash doc))
  , ("old Literal refuses", refused (projectWordLiteralPlan want method docHash sourceHash doc))
  , ("old Word2Int refuses", refused (projectWord2IntPlan want method docHash sourceHash doc))
  , ("old Int2Word refuses", refused (projectInt2WordPlan want method docHash sourceHash doc))
  , ("old IntToInt64 refuses", refused (projectIntToInt64Plan want method docHash sourceHash doc))
  , ("old Int64ToInt refuses", refused (projectInt64ToIntPlan want method docHash sourceHash doc))
  , ("opposite cast refuses", refused (projectWith opposite want method docHash sourceHash doc))
  ]
  where
    want = wanted direction
    doc = base direction
    binary = MethodSpec (mOwner method) (mName method) 0 1
    opposite = if direction == Word64ToWord then WordToWord64 else Word64ToWord

main :: IO ()
main = do
  let perDirection direction = positiveChecks direction ++ modelChecks direction
        ++ [(name, refused (project direction doc)) | (name, doc) <- negativeDocuments direction]
        ++ parameterChecks direction ++ layoutChecks direction ++ crossChecks direction
      checks = [(show direction ++ ": " ++ name, passed)
        | direction <- directions, (name, passed) <- perDirection direction]
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word64CastCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
