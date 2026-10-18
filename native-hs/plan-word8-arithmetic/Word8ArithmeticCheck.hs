-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source admission and physical-method model checks. Synthetic
-- documents deliberately omit the caller's full-document validation envelope;
-- they are neither frontend exports nor an independent native oracle.
-- The model interprets the emitted bank/locals/stack and JVM Int64 operations;
-- expected results independently use Integer arithmetic modulo 256.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-word8-arithmetic, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. Use the existing bounded resource/sandbox runner.
-- GHC compilation, fresh fixture capture and native/JAR execution are UNRUN.
module Main (main) where

import Data.Bits ((.&.))
import Data.Int (Int64)
import Word8Arithmetic (projectWord8ArithmeticPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawPlusWord8" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, global :: JVal
first = local "x" "0"
second = local "y" "0"
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawPlusWord8"), ("ns", JStr "v"), ("unit", JStr "main")]

var, arg :: JVal -> JVal
var ident = JObj [("var", ident)]
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word8"])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first, arg second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op"),
       ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr "word8"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr "word8"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "plusWord8#" [var first, var second]

data Step = Key String | Index Int
  deriving (Show)

-- A wrong path leaves the positive unchanged: its refusal assertion fails.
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
project = projectWord8ArithmeticPlan wanted method docHash sourceHash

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

operations :: [(String, Op, Integer -> Integer -> Integer)]
operations = [("plusWord8#", OLAdd, (+)), ("subWord8#", OLSub, (-)), ("timesWord8#", OLMul, (*))]

expectedCode :: Op -> [Op]
expectedCode operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLLoad 4, operation, OLdcLong 255, OLAnd, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical unsigned8 " ++ name, accepted (document name [var first, var second])
      (\plan -> pCode plan == expectedCode operation && length (pCode plan) == 24 && roundTrip plan))
  | (name, operation, _) <- operations]
  ++ [("fixed slots and ABI", accepted base (\plan -> pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]))
     ,("bound worker/method/hashes/v1.1", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawPlusWord8" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11))
     ,("same name different ordinal full matching", accepted sameName roundTrip)
     ,("max local ordinal full matching", accepted (changeFirst "ord" (JNum "2147483647")) roundTrip)
     ,("consistent local rename", accepted (changeFirst "name" (JStr "renamed")) roundTrip)
     ,("top canonical ordinal", accepted
        (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ,("bind-group top selection", accepted (JObj [("bindings", JArr
        [JObj [("kind", JStr "bind"), ("rec", JBool False),
          ("binds", JArr [entry "plusWord8#" [var first, var second]])]])]) roundTrip)
     ,("object order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("existing uppercase hex contract", case projectWord8ArithmeticPlan wanted method
          (replicate 64 'A') (replicate 64 'B') base of
            Left _ -> False
            Right plan -> roundTrip plan)]
  where
    sameName = alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "x" "1"))
      (alter (bodyPath ++ [Key "args", Index 1, Key "var"]) (const (local "x" "1")) base)
    changeFirst key value = alter (formalPath ++ [Key "id"]) (put key value)
      (alter (operandPath ++ [Key "var"]) (put key value) base)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Physical model: JVM long arithmetic wraps at 64 bits, then LONG bitwise
-- AND zero-extends the result to [0,255]. Bank1 must remain unchanged.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan left right = go (pCode plan) [] [] (left, right)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLdcLong n : ops) stack locals bank = go ops (Wide (fromInteger n) : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLALoad : ops) (Small 1 : BankValue : stack) locals bank = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLAdd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l + r) : stack) locals bank
    go (OLSub : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l - r) : stack) locals bank
    go (OLMul : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l * r) : stack) locals bank
    go (OLAnd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l .&. r) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, other) = go ops stack locals (n, other)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

unsigned8 :: Integer -> Int64
unsigned8 number = fromInteger (number `mod` 256)

modelInputs :: [Int64]
modelInputs = [0, 1, 2, 3, 7, 63, 64, 127, 128, 129, 254, 255]

modelChecks :: [(String, Bool)]
modelChecks =
  [("Integer modulo256 vs physical " ++ name ++ " " ++ show (left, right),
      accepted (document name [var first, var second]) (\plan ->
        runPlan plan left right == Right (unsigned8 (reference (toInteger left) (toInteger right)), right)))
  | (name, _, reference) <- operations, left <- modelInputs, right <- modelInputs]
  ++ [("explicit overflow edge " ++ show (name, left, right),
        accepted (document name [var first, var second]) (\plan -> runPlan plan left right == Right (expected, right)))
      | (name, left, right, expected) <-
          [("plusWord8#", 255, 1, 0), ("subWord8#", 0, 1, 255),
           ("timesWord8#", 255, 255, 1), ("timesWord8#", 128, 2, 0),
           ("subWord8#", 7, 2, 5), ("subWord8#", 2, 7, 251)]]
  ++ [("model detects removed mask", accepted base (\plan ->
        runPlan (plan {pCode = filter (`notElem` [OLdcLong 255, OLAnd]) (pCode plan)}) 255 1
          == Right (256, 1)))
     ,("model detects reversed subtraction", accepted (document "subWord8#" [var first, var second]) (\plan ->
        runPlan (plan {pCode = map swapLoad (pCode plan)}) 7 2 == Right (251, 2)))
     ,("model detects seven-bit mask", accepted base (\plan ->
        runPlan (plan {pCode = map (\op -> if op == OLdcLong 255 then OLdcLong 127 else op) (pCode plan)}) 128 0
          == Right (0, 0)))]
  where
    swapLoad (OLLoad 2) = OLLoad 4
    swapLoad (OLLoad 4) = OLLoad 2
    swapLoad operation = operation

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [("reversed ordered operands", document "subWord8#" [var second, var first])
  ,("repeated operand", document "plusWord8#" [var first, var first])
  ,("literal operand", document "plusWord8#" [var first, JObj [("lit", JObj
      [("l", JStr "number"), ("type", JStr "word8"), ("value", JStr "1")])]])
  ,("duplicate formal", alter (rhsPath ++ [Key "args"]) (const (JArr [arg first, arg first]))
      (alter bodyPath (put "args" (JArr [var first, var first])) base))
  ,("qualified formal is not local", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  ,("qualified operand is not local formal", alter (operandPath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  ,("capture", alter rhsPath (put "free" (JArr [first])) base)
  ,("missing free", alter rhsPath (dropKey "free") base)
  ,("nonclosure", alter rhsPath (put "kind" (JStr "con")) base)
  ,("wrong operation kind", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  ,("malformed document", JArr [])
  ,("missing bindings", JObj [])
  ,("empty bindings", JObj [("bindings", JArr [])])
  ,("ambiguous worker", JObj [("bindings", JArr
      [entry "plusWord8#" [var first, var second], entry "timesWord8#" [var first, var second]])])
  ,("ordinal ambiguity", JObj [("bindings", JArr [entry "plusWord8#" [var first, var second],
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entry "plusWord8#" [var first, var second])])])
  ,("operand extra field", alter operandPath (put "extra" (JBool True)) base)
  ,("operand duplicate var", alter operandPath (duplicate "var" first) base)]
  ++ [("missing required " ++ name, alter path (dropKey name) base)
      | (path, names) <- [(bindingPath, ["binder", "rhs"]), (rhsPath, ["args", "body", "kind", "type_reps", "update"]),
          (bodyPath, ["args", "e", "op", "result_reps"]), (formalPath, ["id", "reps"])]
      , name <- names]
  ++ [("duplicate shape " ++ show path, alter path (duplicate key value) base)
      | (path, key, value) <- [([], "bindings", JArr []), (bindingPath, "rhs", JObj []),
          (rhsPath, "body", JObj []), (bodyPath, "e", JStr "op"), (formalPath, "id", first),
          (formalPath ++ [Key "id"], "name", JStr "x"), (bodyPath ++ [Key "op"], "name", JStr "plusWord8#")]]
  ++ [("wrong identity " ++ show path ++ " " ++ key, alter path (put key value) base)
      | path <- [bindingPath ++ [Key "binder", Key "id"], formalPath ++ [Key "id"], operandPath ++ [Key "var"]]
      , (key, value) <- [("name", JStr "different"), ("ns", JStr "f"), ("entity", JStr "data-con"),
          ("parent", JStr "P"), ("unit", JStr "other"), ("module", JStr "Other")]]
  ++ [("consistent invalid local ordinal " ++ ordinal,
        alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum ordinal)) base))
      | ordinal <- ["-1", "01", "1.0", "2147483648", "", "\x0661"]]
  ++ [("consistently qualified formal refuses", alter (formalPath ++ [Key "id"]) qualify
        (alter (operandPath ++ [Key "var"]) qualify base))
      | let qualify = put "unit" (JStr "main") . put "module" (JStr "Main")]
  ++ [("operand changed/dropped ord " ++ ordinal, alter (operandPath ++ [Key "var"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["1", "-1", "01", "1.0", "2147483648", "", "\x0661"]]
  ++ [("missing local identity " ++ name, alter (formalPath ++ [Key "id"]) (dropKey name) base)
      | name <- ["ord", "entity", "name", "ns"]]
  ++ [("missing operand identity " ++ name, alter (operandPath ++ [Key "var"]) (dropKey name) base)
      | name <- ["ord", "entity", "name", "ns"]]
  ++ [("noninteger local ordinal", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) base)
     ,("malformed top ordinal", alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "01")) base)]
  ++ [("wrong reps " ++ show path ++ " " ++ rep, alter path (put name (JArr [JStr rep])) base)
      | (path, name) <- [(formalPath, "reps"), (rhsPath ++ [Key "args", Index 1], "reps"),
          (rhsPath, "type_reps"), (bodyPath, "result_reps")]
      , rep <- ["int", "word", "int8", "word16", "word64", "float", "lifted", "void"]]
  ++ [("wrong top reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word8"])) base)
     ,("empty rep list", alter formalPath (put "reps" (JArr [])) base)
     ,("multi rep list", alter bodyPath (put "result_reps" (JArr [JStr "word8", JStr "word8"])) base)]
  ++ [("wrong update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("nested body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "lit", "tick"]]
  ++ [("different primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["plusWord#", "minusWord#", "timesWord#", "plusInt8#", "subInt8#", "timesInt8#", "plusWord64#",
          "narrow8Word#", "wordToWord8#", "notWord8#", "plusWord8", "uncheckedShiftLWord8#"]]
  ++ [("formal arity " ++ show (length args), alter rhsPath (put "args" (JArr args)) base)
      | args <- [[], [arg first], [arg first, arg second, arg (local "z" "0")]]]
  ++ [("operand arity " ++ show (length args), alter bodyPath (put "args" (JArr args)) base)
      | args <- [[], [var first], [var first, var second, var first]]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed bank refusal " ++ show (x, y), refused
      (projectWord8ArithmeticPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2)]]
  ++ [("hash refusal " ++ show hash, refused (projectWord8ArithmeticPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectWord8ArithmeticPlan wanted method docHash "bad" base))]
  ++ [("method name refusal " ++ name, refused
        (projectWord8ArithmeticPlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["", "b", "b-1", "b+1", "entry", "b\x0661"]]
  ++ [("method owner refusal " ++ owner, refused
        (projectWord8ArithmeticPlan wanted (method {msOwner = owner}) docHash sourceHash base))
      | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity refusal " ++ name, refused (projectWord8ArithmeticPlan different method docHash sourceHash base))
      | (name, different) <- [("unit", wanted {wwUnit = "other"}), ("module", wanted {wwModule = "Other"}),
          ("name", wanted {wwName = "other"}), ("ns", wanted {wwNs = "f"})]]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [("overlapping long slots", refused (validatePlan (plan {pSlots =
        [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
    ,("upper TOP load", refused (validatePlan (plan {pCode = map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
    ,("uninitialized result", refused (validatePlan (plan {pCode = filter (/= OLStore 6) (pCode plan)})))
    ,("INT mask type", refused (validatePlan (plan {pCode = map (\op -> if op == OLdcLong 255 then OLdcInt 255 else op) (pCode plan)})))
    ,("missing mask operand", refused (validatePlan (plan {pCode = filter (/= OLdcLong 255) (pCode plan)})))
    ,("old gate cannot admit land", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = planGate}})))
    ,("old raw gate cannot decode land", refused (parseJson (encodePlan (plan {pAdmission =
        (pAdmission plan) {aGate = planGate}})) >>= decodePlan))
    ,("return code malformed", case reverse (pCode plan) of
       [] -> False -- Unexpected empty code must fail this control.
       _ : prefix -> refused (validatePlan (plan {pCode = reverse prefix ++ [OLdcInt 0, OIReturn]})))
    ,("instruction cap", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ,("slot cap", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word8ArithmeticCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
