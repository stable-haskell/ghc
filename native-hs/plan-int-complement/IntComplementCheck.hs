-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure Int# complement gate/physical-plan regressions. Synthetic documents
-- are NOT captured frontend output or native/JVM differential evidence.
-- Full canonical/schema/header/semantic validation is a caller prerequisite.
-- The independent signed bitwise model checks the entire physical bank/local
-- and explicit RETURN traffic, not just recognition of notI# or two lsubs.
-- Source fixture capture/native/JAR execution are UNRUN.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-int-complement, plan-word-complement, plan-int-negate,
-- plan-int-bit, plan-model, jstg-reader, jstg-lowerer, worker-encoder.
-- Existing bounded sandbox/guard only; no production/shared wiring here.
module Main (main) where

import Data.Bits (complement)
import Data.Int (Int64)
import IntBit (projectIntBitPlan)
import IntComplement (projectIntComplementPlan)
import IntNegate (projectNegatePlan)
import Jstg.Gate (requirePlusOneWorker)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordComplement (projectWordComplementPlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawComplementI" "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local, global, argument, operation, entry, base :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawComplementI"), ("ns", JStr "v"), ("unit", JStr "main")]
argument = JObj [("id", local), ("reps", JArr [JStr "int"])]
operation = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr "notI#")]),
  ("result_reps", JArr [JStr "int"])]
entry = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
      ("body", operation), ("type_reps", JArr [JStr "int"])])]
base = JObj [("bindings", JArr [entry])]

data Step = Key String | Index Int

-- A wrong mutation path leaves the admitted fixture unchanged, causing its
-- refusal assertion to fail rather than silently manufacturing a negative.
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
project = projectIntComplementPlan wanted method docHash sourceHash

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

-- Exact unary ABI: no bank 1 access and no fictitious second formal.
expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLdcLong 0, OLLoad 2, OLSub, OLdcLong 1, OLSub, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact 19-op unary method", accepted base (\plan -> pCode plan == expectedCode && length (pCode plan) == 19))
  , ("physical slots and reserved ABI", accepted base (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved plan == exactReserved))
  , ("source document target and admission bindings", accepted base (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" "rawComplementI" "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("encode decode validate", accepted base roundTrip)
  , ("key order is irrelevant", accepted (reverseObjects base) roundTrip)
  , ("bind group selection", accepted (JObj [("bindings", JArr
      [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry])]])]) roundTrip)
  , ("consistent renamed local", accepted (changeLocal "name" (JStr "renamed")) roundTrip)
  , ("bounded local ordinal", accepted (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , ("internal global ordinal selectable", accepted
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
  ]
  where
    changeLocal key value =
      alter (formalPath ++ [Key "id"]) (put key value)
        (alter (operandPath ++ [Key "var"]) (put key value) base)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Full physical execution uses signed Int64 subtraction (with wrap),
-- whereas the expected value uses the base library's BITWISE complement.
-- A distinct untouched bank1 value detects wrong-bank output; expectedCode
-- above separately forbids even unused reads from a fictitious argument.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan input sentinel = go (pCode plan) [] [] (input, sentinel)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64)
       -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLdcLong n : ops) stack locals bank = go ops (Wide (fromInteger n) : stack) locals bank
    go (OLALoad : ops) (Small n : BankValue : stack) locals bank
      | n == 0 = go ops (Wide (fst bank) : stack) locals bank
      | n == 1 = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLSub : ops) (Wide r : Wide l : stack) locals bank =
      go ops (Wide (l - r) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, other) =
      go ops stack locals (n, other)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

modelInputs :: [Int64]
modelInputs = [0, 1, -1, minBound, maxBound, 2, -2, 7, -9, minBound + 1,
  81985529216486895, -81985529216486896]
  ++ concat [[fromInteger (2 ^ bit), fromInteger (2 ^ bit - 1)] | bit <- [0 .. 63 :: Int]]

modelChecks :: [(String, Bool)]
modelChecks =
  [("independent signed64 bitwise model " ++ show input,
      accepted base (\plan -> runPlan plan input 91 == Right (complement input, 91)))
  | input <- modelInputs]
  ++ [("complement is an involution " ++ show input,
      accepted base (\plan -> (runPlan plan input 91 >>= \(firstResult, other) -> runPlan plan firstResult other)
        == Right (input, 91)))
     | input <- [0, 1, -1, minBound, maxBound, 81985529216486895]]
  ++ [("explicit signed endpoint " ++ show input, accepted base (\plan -> runPlan plan input 91 == Right (expected, 91)))
     | (input, expected) <- [(0, -1), (-1, 0), (1, -2), (-2, 1), (minBound, maxBound), (maxBound, minBound)]]
  ++ [("missing minus-one mutation discriminated", accepted base (\plan ->
      let wrong = plan {pCode = map (\op -> if op == OLdcLong 1 then OLdcLong 0 else op) (pCode plan)}
      in runPlan wrong 0 91 /= Right (-1, 91)))]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("non-object document", JNull)
  , ("missing binding", JObj [("bindings", JArr [])])
  , ("non-array bindings", JObj [("bindings", entry)])
  , ("nested binding is not top level", JObj [("bindings", JArr [JObj [("body", entry)]])])
  , ("ambiguous binding", JObj [("bindings", JArr [entry, entry])])
  , ("different ordinals still ambiguous selector", JObj [("bindings", JArr
      [entry, alter [Key "binder", Key "id"] (put "ord" (JNum "1")) entry])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate formal identity", alter formalPath (duplicate "id" local) base)
  , ("missing formal reps", alter formalPath (dropKey "reps") base)
  , ("duplicate formal reps", alter formalPath (duplicate "reps" (JArr [JStr "int"])) base)
  , ("duplicate operand identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("no formal", alter rhsPath (put "args" (JArr [])) base)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argument, argument])) base)
  , ("different unused second formal", alter rhsPath
      (put "args" (JArr [argument, alter [Key "id"] (put "name" (JStr "unused")) argument])) base)
  , ("capture", alter rhsPath (put "free" (JArr [local])) base)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "int", JStr "int"])) base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "int", JStr "int"])) base)
  , ("no op operand", alter bodyPath (put "args" (JArr [])) base)
  , ("two op operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) base)
  , ("literal operand", alter operandPath (const literalZero) base)
  , ("malformed literal is still not a formal", alter operandPath
      (const (JObj [("lit", JObj [("value", JNum "-1")])])) base)
  , ("literal and variable", alter operandPath (put "lit" (JObj [])) base)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) base)
  , ("operand missing ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "notI#")) base)
  , ("foreign op", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int"])) base)
  , ("input rewritten to binary subtraction", alter bodyPath
      (put "op" (JObj [("k", JStr "primop"), ("name", JStr "-#")])
        . put "args" (JArr [literalZero, JObj [("var", local)]])) base)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) base)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) base)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update mode " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "int8", "int16", "int32", "int64", "word64", "addr", "void"]]
  ++ [("return rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "word64", "int64", "addr", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "word64", "int64", "addr", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("unrelated primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["+#", "-#", "*#", "plusWord#", "minusWord#", "timesWord#", "not#", "not64#", "notWord8#", "notWord16#", "notWord32#", "negateInt#", "xorI#", "xor#"]]
  ++ [("operand identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) base)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"),
          ("parent", JStr "other")]]
  ++ [("wanted identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) base)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [("formal ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) base)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  where
    literalZero = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "0")])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("method name " ++ show name, refused (projectIntComplementPlan wanted (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "bnotdigits", "b00", "b01", "b2147483648", "b\x0661", "b1\n"]]
  ++ [("bad owner", refused (projectIntComplementPlan wanted (method {mOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("empty identity", refused (projectIntComplementPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("wrong namespace", refused (projectIntComplementPlan (wanted {wwNs = "d"}) method docHash sourceHash base))
     ,("bad source hash", refused (projectIntComplementPlan wanted method docHash "bad" base))]
  ++ [("bad document hash " ++ show hash, refused (projectIntComplementPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisite", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , ("split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , ("upper-half load refuses", refused (validatePlan (plan
        {pCode = map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
    , ("uninitialized argument refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , ("slot cap refuses", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , ("instruction cap refuses", refused (validatePlan (plan
        {pCode = pCode plan ++ replicate limitMaxInstructions (OLdcLong 0)})))
    , ("bank zero prologue is explicit", take 6 (pCode plan) ==
        [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2])
    ]

-- This is an original-v1 method: later known gates retain old ops, while
-- unknown gates may parse structurally but must refuse typed admission.
gateChecks :: [(String, Bool)]
gateChecks = case project base of
  Left _ -> [("gate prerequisite", False)]
  Right plan ->
    let withGate gate = plan {pAdmission = (pAdmission plan) {aGate = gate}}
        raw gate = parseJson (encodePlan (withGate gate)) >>= decodePlan
    in [("original v1 gate", aGate (pAdmission plan) == planGate)
       ,("v1.1 retains old ops", validatePlan (withGate planGateV11) == Right ())
       ,("v1.2 retains old ops", validatePlan (withGate planGateV12) == Right ())
       ,("unknown gate typed refusal", refused (validatePlan (withGate "native-plan-v2")))
       ,("unknown gate old ops structurally parse", case raw "native-plan-v2" of Right _ -> True; Left _ -> False)]

-- Related APIs preserve their own accepted source shapes. A semantic rewrite
-- of an input body cannot manufacture this ORIGINAL notI# admission.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks =
  [("notI# is outside WordComplement", refused (projectWordComplementPlan wanted method docHash sourceHash base))
  ,("notI# is outside IntNegate", refused (projectNegatePlan wanted method docHash sourceHash base))
  ,("notI# is outside binary IntBit", refused (projectIntBitPlan wanted binaryMethod docHash sourceHash base))
  ,("notI# is outside legacy strict T1", refused (requirePlusOneWorker entry))
  ,("Word not# lane retained", refused (project wordDoc)
      && case projectWordComplementPlan wanted method docHash sourceHash wordDoc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
  ,("negateInt# lane retained", refused (project negateDoc)
      && case projectNegatePlan wanted method docHash sourceHash negateDoc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
  ,("binary andI# lane retained", refused (project binaryDoc)
      && case projectIntBitPlan wanted binaryMethod docHash sourceHash binaryDoc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)]
  where
    binaryMethod = MethodSpec "hs/main/Main" "b7" 0 1
    wordDoc = alter formalPath (put "reps" (JArr [JStr "word"]))
      (alter rhsPath (put "type_reps" (JArr [JStr "word"]))
        (alter bodyPath (put "result_reps" (JArr [JStr "word"]))
          (alter (bodyPath ++ [Key "op"]) (put "name" (JStr "not#")) base)))
    negateDoc = alter (bodyPath ++ [Key "op"]) (put "name" (JStr "negateInt#")) base
    second = put "name" (JStr "y") local
    secondArg = put "id" second argument
    binaryDoc = alter rhsPath (put "args" (JArr [argument, secondArg]))
      (alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", second)]]))
        (alter (bodyPath ++ [Key "op"]) (put "name" (JStr "andI#")) base))

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ gateChecks ++ crossLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("IntComplementCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
