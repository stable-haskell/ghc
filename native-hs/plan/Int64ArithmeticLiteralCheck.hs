-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused unary Int64# literal admission and physical-plan controls.
-- Synthetic models are NOT captured frontend output or native/JVM oracles.
-- Original full-document validation, hashes and actual target binding remain
-- caller prerequisites. Fresh fixture shape/native/JAR execution is UNRUN.
-- Strict pinned GHC -Wall -Werror, base, and existing module import paths:
-- plan-int64-arithmetic-literal, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. No new library or alternate validation/lowering pipeline.
-- Cross-lane separation is covered by refusal cases here (Int reps, Int
-- operator names, var/var, non-canonical literals); no sibling projector is
-- imported, so this check couples to no other lane's module.
module Main (main) where

import Data.Int (Int64)
import Data.List (isInfixOf)
import Int64ArithmeticLiteral (projectInt64ArithmeticLiteralPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawLitAddI64" "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, global :: JVal
first = local "x" "0"
second = local "y" "0"
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawLitAddI64"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int64"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "int64"])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int64"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int64"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "subInt64#" [var first, lit "1"]

-- Total mutations: a missing fixture path leaves the positive document
-- unchanged, so a supposed refusal case FAILS rather than silently passing.
data Step = Key String | Index Int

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
project = projectInt64ArithmeticLiteralPlan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

containsRefusal :: String -> Either String a -> Bool
containsRefusal fragment (Left why) = fragment `isInfixOf` why
containsRefusal _ (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

-- Pin the observable physical ABI, not just the operator name: source order,
-- unary bank0 input, cat-2 local intervals, result bank0 and explicit RETURN.
expectedCode :: [Op] -> Op -> [Op]
expectedCode loads operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ]
  ++ loads ++ [operation, OLStore 4]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

-- Mathematical signed values map directly to OLdcLong. Includes full
-- 20-character minBound, zero/one/negative and both signed endpoints.
literalEdges :: [Integer]
literalEdges = [0, 1, -1, 3, 9223372036854775807, -9223372036854775808, -9223372036854775807]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("literal physical " ++ name ++ " " ++ show number ++ " position " ++ show leftLiteral,
      accepted (document name (if leftLiteral then [lit digits, var first] else [var first, lit digits]))
        (\plan -> pCode plan == expectedCode loads operation
          && length (pCode plan) == 17 && roundTrip plan))
  | (name, operation) <- [("plusInt64#", OLAdd), ("subInt64#", OLSub), ("timesInt64#", OLMul)]
  , number <- literalEdges, let digits = show number
  , leftLiteral <- [False, True]
  , let loads = if leftLiteral then [OLdcLong number, OLLoad 2] else [OLLoad 2, OLdcLong number] ]
  ++ [("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawLitAddI64" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry "subInt64#" [var first, lit "1"]])]])]) roundTrip)
     ,("key order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("largest formal ordinal", accepted (alter (formalPath ++ [Key "id"])
          (put "ord" (JNum "2147483647"))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum "2147483647")) base)) roundTrip)
     ,("consistent renamed formal y", accepted namedY roundTrip)
     ,("global ordinal retained at selection", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)]
  where
    namedY = alter (formalPath ++ [Key "id"]) (const (local "y" "0"))
      (alter (operandPath ++ [Key "var"]) (const (local "y" "0")) base)

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("non-object document", JNull)
  , ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "subInt64#" [var first, lit "1"], entry "plusInt64#" [lit "1", var first]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "subInt64#" [var first, lit "1"])]])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("unknown identity field", alter (operandPath ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
  , ("duplicate formal identities", alter rhsPath (put "args" (JArr [arg first, arg first])) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("formal ordinal string", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) base)
  , ("operand ordinal missing", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("fully qualified operand decoy", alter (operandPath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("operand has var and lit", alter operandPath (put "lit" (JObj [])) base)
  , ("operand has extra field", alter operandPath (put "extra" (JBool True)) base)
  , ("empty operand", alter operandPath (const (JObj [])) base)
  , ("missing operation", alter bodyPath (dropKey "op") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "plusInt64#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
  , ("two formals still refuse even with direct literal body", alter rhsPath (put "args" (JArr [arg first, arg second])) base)
  , ("both literals refuse", document "plusInt64#" [lit "0", lit "-1"])
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "0")])) base)
  , ("capture", alter rhsPath (put "free" (JArr [first])) base)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("missing update", alter rhsPath (dropKey "update") base)
  , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int64"])) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "int64", JStr "int64"])) base)
  , ("int formal refused", alter formalPath (put "reps" (JArr [JStr "int"])) base)
  , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
  , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("int return refused", alter rhsPath (put "type_reps" (JArr [JStr "int"])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "int64", JStr "int64"])) base)
  , ("int op result refused", alter bodyPath (put "result_reps" (JArr [JStr "int"])) base)
  , ("same-formal var/var refuses", document "subInt64#" [var first, var first])
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  , ("different global ordinals still ambiguous", JObj [("bindings", JArr
      [entry "plusInt64#" [var first, lit "1"], alter [Key "binder", Key "id"]
        (put "ord" (JNum "1")) (entry "plusInt64#" [var first, lit "1"])])])
  , ("global ordinal is canonical", alter (bindingPath ++ [Key "binder", Key "id"])
      (put "ord" (JNum "01")) base)
  , ("noncanonical literal on left", document "subInt64#" [lit "-0", var first])
  , ("out-of-range literal on left", document "subInt64#" [lit "-9223372036854775809", var first])
  , ("left literal extra key", document "subInt64#"
      [alter [Key "lit"] (put "extra" JNull) (lit "1"), var first])
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "int8", "int32", "word64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["+#", "-#", "*#", "plusWord64#", "plusWord#", "minusWord#", "timesWord#",
          "negateInt64#", "not64#", "intToInt64#", "int64ToInt#", "narrow64Int#",
          "uncheckedIShiftL64#", "plusInt64", "timesInt64"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("noncanonical/out-of-range literal " ++ show digits, document "plusInt64#" [var first, lit digits])
      | digits <- ["", "-", "+", "+0", "+1", "--1", "-+1", "+-1", "00", "01", "-00", "-01", "-0",
          " 1", "1 ", "1.0", "1e2", "1E0", "9223372036854775808", "-9223372036854775809",
          "9999999999999999999", "-9999999999999999999", "18446744073709551615",
          "99999999999999999999", replicate 21 '9', '-' : replicate 20 '9', "1\n", "\t0"]]
  ++ [("literal type " ++ rep, document "plusInt64#" [var first,
        alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
      | rep <- ["int", "word", "int8", "word64", "float", "char"]]
  ++ [("literal structure " ++ label, document "plusInt64#" [var first, value])
      | (label, value) <-
          [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (lit "1"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "1"))
          ,("missing value", alter [Key "lit"] (dropKey "value") (lit "1"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (lit "1"))
          ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (lit "1"))
          ,("not object", JObj [("lit", JStr "1")])]]

-- A synthetic two-formal app wrapper remains outside the unary direct gate.
-- This is a refusal model, not a claim about a captured compiler worker name.
twoArgWrapper :: JVal
twoArgWrapper = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawArithmeticLitWrapperI64"))
  (alter rhsPath (put "args" (JArr [arg first, arg second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", global), ("args", JArr [var second])])) base))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused
      (projectInt64ArithmeticLiteralPlan wanted (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "b1x"]]
  ++ [("bad owner " ++ show owner, refused
        (projectInt64ArithmeticLiteralPlan wanted (method {mOwner = owner}) docHash sourceHash base))
     | owner <- ["", "java/lang/Object", "hs/main.Main"]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectInt64ArithmeticLiteralPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectInt64ArithmeticLiteralPlan wanted method docHash "not-a-hash" base))
     ,("unknown namespace", refused (projectInt64ArithmeticLiteralPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectInt64ArithmeticLiteralPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ,("two-argument app wrapper refuses", refused
        (projectInt64ArithmeticLiteralPlan (wanted {wwName = "rawArithmeticLitWrapperI64"}) method docHash sourceHash twoArgWrapper))]

-- The unary lane takes a bankless MethodRef: parent routing enforces the
-- single bank-0 input, so bank discipline is pinned by the physical layout
-- below (REF/INT operand, upper-half and uninitialized-local refusals) rather
-- than by a remappable bank parameter.
layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name | (name, _) <- operations]
  where
    checks name = case project (document name [var first, lit "1"]) of
      Left _ -> [("layout prerequisites", False)]
      Right plan ->
        [ (name ++ " overlap refuses", refused (validatePlan (plan
          {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
        , (name ++ " slot limit refuses", refused (validatePlan (plan
          {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
        , (name ++ " category-two split refuses", refused (validatePlan (plan
          {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
        , (name ++ " upper-half local load refuses", refused (validatePlan (plan
          {pCode = map (\operation -> if operation == OLLoad 2 then OLLoad 3 else operation) (pCode plan)})))
        , (name ++ " uninitialized result refuses", refused (validatePlan (plan
          {pCode = filter (/= OLStore 4) (pCode plan)})))
        , (name ++ " instruction limit refuses", refused (validatePlan (plan
          {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
        , (name ++ " LONG underflow refuses", refused (validatePlan (plan
            {pCode = filter (/= OLLoad 2) (pCode plan)})))
        , (name ++ " INT operand refuses", refused (validatePlan (plan
            {pCode = map (\instruction -> if instruction == OLLoad 2 then OLdcInt 0 else instruction) (pCode plan)})))
        , (name ++ " REF operand refuses", refused (validatePlan (plan
            {pCode = map (\instruction -> if instruction == OLLoad 2 then OALoad 1 else instruction) (pCode plan)})))
        ]

-- Interpret the FULL emitted physical traffic with Int64 operations. The
-- expected value below instead uses unbounded Integer arithmetic plus an
-- explicit modulo/signed reduction. A distinct sentinel in bank1 detects
-- accidental bank reads/writes; the exact code assertion separately forbids
-- all bank1 accesses, including unused reads.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan x y = go (pCode plan) [] [] (x, y)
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
    go (OLAdd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l + r) : stack) locals bank
    go (OLSub : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l - r) : stack) locals bank
    go (OLMul : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l * r) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, yBank) =
      go ops stack locals (n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

operations :: [(String, Op)]
operations = [("plusInt64#", OLAdd), ("subInt64#", OLSub), ("timesInt64#", OLMul)]

edgeInputs :: [Int64]
edgeInputs = [0, 1, -1, 3, -7, maxBound, minBound, minBound + 1]

referenceArithmetic :: String -> Integer -> Integer -> Either String Integer
referenceArithmetic name left right = do
  total <- case name of
    "plusInt64#" -> Right (left + right)
    "subInt64#" -> Right (left - right)
    "timesInt64#" -> Right (left * right)
    _ -> Left "unknown reference operation"
  let low = total `mod` 18446744073709551616
  Right (if low < 9223372036854775808 then low else low - 18446744073709551616)

modelChecks :: [(String, Bool)]
modelChecks =
  [("signed arithmetic model " ++ name ++ " " ++ show number ++ " left " ++ show leftLiteral ++ " input " ++ show x,
    accepted doc (\plan -> case referenceArithmetic name left right of
      Right expected -> runPlan plan x 91 == Right (fromInteger expected, 91)
      Left _ -> False))
  | (name, _) <- operations, number <- literalEdges
  , leftLiteral <- [False, True], x <- edgeInputs
  , let doc = document name (if leftLiteral then [lit (show number), var first] else [var first, lit (show number)])
        left = if leftLiteral then number else toInteger x
        right = if leftLiteral then toInteger x else number]

-- Arithmetic uses the ORIGINAL v1 vocabulary. Later gates also retain those
-- old ops; an unknown gate may parse old ops structurally but fails typed use.
gateChecks :: [(String, Bool)]
gateChecks = concat
  [case project (document name [var first, lit "1"]) of
    Left _ -> [(name ++ " gate prerequisites", False)]
    Right plan ->
      let withGate gate = plan {pAdmission = (pAdmission plan) {aGate = gate}}
          raw gate = parseJson (encodePlan (withGate gate)) >>= decodePlan
      in [(name ++ " exact v1 admission", aGate (pAdmission plan) == planGate && roundTrip plan)
         ,(name ++ " v1.1 old ops retained", validatePlan (withGate planGateV11) == Right ())
         ,(name ++ " v1.2 old ops retained", validatePlan (withGate planGateV12) == Right ())
         ,(name ++ " future typed refusal", refused (validatePlan (withGate "native-plan-v2")))
         ,(name ++ " future raw old ops parse", case raw "native-plan-v2" of Right _ -> True; Left _ -> False)
         ]
  | (name, _) <- operations]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ gateChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Int64ArithmeticLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
