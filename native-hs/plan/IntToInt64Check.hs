-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Int# -> Int64# jvm64 source/physical-bank checks. Synthetic
-- documents below are unit models, not frontend captures or native oracles.
-- Full document validation and established source/document hashes belong to
-- the caller. Fresh original-op fixture capture and native/JAR remain owed.
-- Strict build: pinned GHC -Wall -Werror, base only, existing project -i paths.
module Main (main) where

import Control.Monad (foldM)
import Data.Int (Int64)
import Data.List (nub)
import Data.Word (Word64)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntToInt64 (projectIntToInt64Plan)
import Int64ToInt (projectInt64ToIntPlan)
import IntBit (projectIntBitPlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectNeqCasePlan, projectOrderCasePlan)
import IntPredicate (projectPredicatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordBit (projectWordBitPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordComplement (projectWordComplementPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)

-- Distinct source reps, identical long bank carrier only on jvm64.
operationName, inputRep, outputRep, workerName :: String
operationName = "intToInt64#"
inputRep = "int"
outputRep = "int64"
workerName = "rawIntToInt64"

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" workerName "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]

global, argument, operation, entry, base :: JVal
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr workerName), ("ns", JStr "v"), ("unit", JStr "main")]
argument = JObj [("id", local), ("reps", JArr [JStr inputRep])]
operation = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr operationName)]),
  ("result_reps", JArr [JStr outputRep])]
entry = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
      ("body", operation), ("type_reps", JArr [JStr outputRep])])]
base = JObj [("bindings", JArr [entry])]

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

project :: JVal -> Either String Plan
project = projectIntToInt64Plan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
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

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact 15-op copy, no arithmetic or conversion", accepts original (\plan ->
      pCode plan == expectedCode && length (pCode plan) == 15))
  , ("physical slots and reserved ABI", accepts original (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved plan == exactReserved))
  , ("source document target and admission bindings", accepts original (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" (workerName) "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("encode decode validate", accepts original roundTrip)
  , ("key order irrelevant", accepts (reverseObjects original) roundTrip)
  , ("nonrecursive top bind group", accepts (group False) roundTrip)
  , ("recursive top bind group", accepts (group True) roundTrip)
  , ("consistent renamed local", accepts (changeLocal "name" (JStr "renamed")) roundTrip)
  , ("largest local ordinal", accepts (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , ("method label zero", acceptedMethod "b0")
  , ("method label int32 maximum", acceptedMethod "b2147483647")
  , ("valid global ordinal with unique selection", accepts
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) original) roundTrip)
  ]
  where
    original = base
    acceptedMethod name = case projectIntToInt64Plan wanted (method {mName = name}) docHash sourceHash original of
      Right plan -> mName (pMethod plan) == name && roundTrip plan
      Left _ -> False
    accepts = accepted
    group recursive = JObj [("bindings", JArr [JObj [("kind", JStr "bind"),
      ("rec", JBool recursive), ("binds", JArr [entry])]])]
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

-- The machine Int input and Int64 result domains agree on the declared 64-bit
-- profile. Unbounded Integer defines the SIGNED interpretation independently
-- of host fromIntegral; Word64 preserves the physical bit image unchanged.
referenceResult :: Word64 -> Integer
referenceResult bits =
  let value = toInteger bits in if value >= 9223372036854775808 then value - 18446744073709551616 else value

observedResult :: Word64 -> Integer
observedResult bits = toInteger (fromIntegral bits :: Int64)

modelChecks :: [(String, Bool)]
modelChecks =
  [("bank bits and interpretation " ++ show bits, accepted base (\plan ->
    case execute plan bits of
      Right (result, untouched) -> result == bits && untouched == sentinel
        && observedResult result == referenceResult bits
      Left _ -> False)) | bits <- bitInputs]

-- Wrong-bank/return mutants must be observable even for an identity operation.
-- No source is rewritten: these are deliberate in-memory physical unit mutants.
modelDiscriminationChecks :: [(String, Bool)]
modelDiscriminationChecks = case project base of
  Left _ -> [("model mutant prerequisite", False)]
  Right plan ->
    [("model detects wrong input bank", detects (plan {pCode = wrongRead (pCode plan)}))
    ,("model detects collateral bank1 write", detects (plan {pCode = wrongWrite (pCode plan)}))
    ,("model detects non-RETURN2", detects (plan {pCode = map wrongStatus (pCode plan)}))]
  where
    detects altered = any (\bits -> execute altered bits /= Right (bits, sentinel)) bitInputs
    wrongRead (entryLabel : OALoad 1 : OGetField : OLdcInt 0 : rest) =
      entryLabel : OALoad 1 : OGetField : OLdcInt 1 : rest
    wrongRead _ = []
    wrongWrite code = case reverse code of
      OIReturn : OLdcInt 2 : OLAStore : OLLoad 4 : OLdcInt 0 : rest ->
        reverse (OIReturn : OLdcInt 2 : OLAStore : OLLoad 4 : OLdcInt 1 : rest)
      _ -> []
    wrongStatus (OLdcInt 2) = OLdcInt 0
    wrongStatus other = other

negativeDocuments :: [(String, JVal)]
negativeDocuments =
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
  , ("duplicate binder id", alter (bindingPath ++ [Key "binder"]) (duplicate "id" global) original)
  , ("duplicate rhs update", alter rhsPath (duplicate "update" (JStr "reentrant")) original)
  , ("duplicate op result", alter bodyPath (duplicate "result_reps" (JArr [JStr outputRep])) original)
  , ("nonobject formal", alter formalPath (const JNull) original)
  , ("nonobject operand", alter operandPath (const (JArr [])) original)
  , ("nonobject op", alter (bodyPath ++ [Key "op"]) (const JNull) original)
  , ("global field parent", alter (bindingPath ++ [Key "binder", Key "id"]) (put "parent" (JStr "T")) original)
  , ("missing binder id", alter (bindingPath ++ [Key "binder"]) (dropKey "id") original)
  , ("empty formal name", alter (formalPath ++ [Key "id"]) (put "name" (JStr "")) original)
  , ("duplicate operand identity key", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) original)
  , ("qualified formal", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) original)
  , ("nonordinal formal", alter (formalPath ++ [Key "id"]) (dropKey "ord") original)
  , ("no formal", alter rhsPath (put "args" (JArr [])) original)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argument, argument])) original)
  , ("capture", alter rhsPath (put "free" (JArr [local])) original)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) original)
  , ("no input rep", alter formalPath (put "reps" (JArr [])) original)
  , ("multiple input reps", alter formalPath (put "reps" (JArr [JStr inputRep, JStr inputRep])) original)
  , ("no output rep", alter rhsPath (put "type_reps" (JArr [])) original)
  , ("multiple result reps", alter bodyPath (put "result_reps" (JArr [JStr outputRep, JStr outputRep])) original)
  , ("no operand", alter bodyPath (put "args" (JArr [])) original)
  , ("two operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) original)
  , ("literal operand", alter operandPath (const literal) original)
  , ("literal plus variable", alter operandPath (put "lit" literal) original)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) original)
  , ("operand lacks ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") original)
  , ("duplicate operation name", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr operationName)) original)
  , ("foreign operation", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
  , ("unlifted top binder", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr inputRep])) original)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) original)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) original)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) original)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("wrong formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) original)
      | rep <- filter (/= inputRep) ["lifted", "int", "word", "word64", "int64", "int8", "word8", "addr", "void"]]
  ++ [("wrong rhs result " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= outputRep) ["lifted", "int", "word", "word64", "int64", "void"]]
  ++ [("wrong op result " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= outputRep) ["lifted", "int", "word", "word64", "int64", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) original)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("wrong original operation " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) original)
      | name <- filter (/= operationName)
          ["word2Int#", "int2Word#", "int64ToInt#", "int64ToWord64#", "word64ToInt64#", "int8ToInt#", "+#", "-#", "*#", "not#", "negateInt#", "plusWord#", "intToWord64#", "word64ToInt#", "chr#"]]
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
    original = base
    selected = entry
    literal = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr inputRep), ("value", JStr "0")])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused (call wanted (method {mName = name}) docHash sourceHash))
      | name <- ["", "b", "b-1", "bnotdigits", "b\x0661", "b1\n", "b00", "b01", "b2147483648"]]
  ++ [("bad owner", refused (call wanted (method {mOwner = "java/lang/Object"}) docHash sourceHash))
     ,("empty worker", refused (call (wanted {wwName = ""}) method docHash sourceHash))
     ,("wrong namespace", refused (call (wanted {wwNs = "d"}) method docHash sourceHash))
     ,("bad source hash", refused (call wanted method docHash "bad"))]
  ++ [("bad document hash " ++ show digest, refused (call wanted method digest sourceHash))
      | digest <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  where
    call want target digest source = projectIntToInt64Plan want target digest source (base)

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisite", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , ("split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , ("upper half refuses", refused (validatePlan (plan {pCode = map (\instruction ->
        if instruction == OLLoad 2 then OLLoad 3 else instruction) (pCode plan)})))
    , ("uninitialized input refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , ("slot limit refuses", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , ("instruction limit refuses", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    , ("wrong slot type refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyInt, SlotDecl 4 2 TyLong]})))
    ]

-- Direct calls keep old source gates independent of parent route counts.
-- No old projector may claim the original intToInt64# envelope merely
-- because its transport is also long. These are unit models, not captures.
crossChecks :: [(String, Bool)]
crossChecks =
  [ ("inverse Int64ToInt refuses", refused (projectInt64ToIntPlan wanted method docHash sourceHash base))
  , ("old LT refuses", refused (projectMvpWorker wanted binary docHash sourceHash base))
  , ("old Eq refuses", refused (projectEqualWorker wanted binary docHash sourceHash base))
  , ("old Arithmetic refuses", refused (projectArithmeticPlan wanted binary docHash sourceHash base))
  , ("old Predicate refuses", refused (projectPredicatePlan wanted binary docHash sourceHash base))
  , ("old Chain refuses", refused (projectChainPlan wanted binary docHash sourceHash base))
  , ("old ChainThree refuses", refused (projectChainThreePlan wanted binary docHash sourceHash base))
  , ("old OrderCase refuses", refused (projectOrderCasePlan wanted binary docHash sourceHash base))
  , ("old NeqCase refuses", refused (projectNeqCasePlan wanted binary docHash sourceHash base))
  , ("old Negate refuses", refused (projectNegatePlan wanted method docHash sourceHash base))
  , ("old Word refuses", refused (projectWordPlan wanted binary docHash sourceHash base))
  , ("old Complement refuses", refused (projectWordComplementPlan wanted method docHash sourceHash base))
  , ("old Literal refuses", refused (projectWordLiteralPlan wanted method docHash sourceHash base))
  , ("old Word2Int refuses", refused (projectWord2IntPlan wanted method docHash sourceHash base))
  , ("old Int2Word refuses", refused (projectInt2WordPlan wanted method docHash sourceHash base))
  , ("old WordBit refuses", refused (projectWordBitPlan wanted binary docHash sourceHash base))
  , ("old WordBitLiteral refuses", refused (projectWordBitLiteralPlan wanted method docHash sourceHash base))
  , ("old IntBit refuses", refused (projectIntBitPlan wanted binary docHash sourceHash base))
  , ("old IntBitLiteral refuses", refused (projectIntBitLiteralPlan wanted method docHash sourceHash base))
  ]
  ++ [("inverse original Int64ToInt retained", refused (project inverseDoc)
       && case projectInt64ToIntPlan wanted method docHash sourceHash inverseDoc of
         Right inversePlan -> validatePlan inversePlan == Right ()
           && aGate (pAdmission inversePlan) == planGate
         Left _ -> False)]
  ++ [("original Word cast retained " ++ name, refused (project doc)
        && case oldProject wanted method docHash sourceHash doc of
          Right plan -> validatePlan plan == Right () && aGate (pAdmission plan) == planGate
          Left _ -> False)
     | (name, fromRep, toRep, oldProject) <-
         [("word2Int#", "word", "int", projectWord2IntPlan), ("int2Word#", "int", "word", projectInt2WordPlan)]
     , let doc = alter formalPath (put "reps" (JArr [JStr fromRep]))
            (alter rhsPath (put "type_reps" (JArr [JStr toRep]))
              (alter bodyPath (put "result_reps" (JArr [JStr toRep]))
                (alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)))]
  where
    inverseDoc = alter formalPath (put "reps" (JArr [JStr "int64"]))
      (alter rhsPath (put "type_reps" (JArr [JStr "int"]))
        (alter bodyPath (put "result_reps" (JArr [JStr "int"]))
          (alter (bodyPath ++ [Key "op"]) (put "name" (JStr "int64ToInt#")) base)))
    binary = MethodSpec (mOwner method) (mName method) 0 1

gateChecks :: [(String, Bool)]
gateChecks = case project base of
  Left _ -> [("gate prerequisites", False)]
  Right plan ->
    [("old v1 admission unchanged", aGate (pAdmission plan) == planGate && roundTrip plan)
    ,("unknown gate refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = "native-plan-v2"}})))
    ,("admission document mismatch refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aDocHash = sourceHash}})))
    ,("admission source mismatch refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aSrcHash = docHash}})))]

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks ++ modelDiscriminationChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ crossChecks ++ gateChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("IntToInt64Check: " ++ show (length checks) ++ " checks passed")
    else exitFailure
