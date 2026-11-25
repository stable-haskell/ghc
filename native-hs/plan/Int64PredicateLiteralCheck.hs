-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused unary Int64# predicate-literal admission and physical ABI checks.
-- Synthetic documents are unit models, not frontend captures/native oracles.
-- The independent Integer comparison model checks signed Int64 LCmp, full
-- bank traffic, forward branches, result writeback and explicit RETURN2.
-- Actual strict build, fixture capture, native and JAR checks remain UNRUN.
module Main (main) where

import Data.Int (Int64)
import Data.List (isInfixOf)
import EqualProject (projectEqualWorker)
import Int64ToInt (projectInt64ToIntPlan)
import Int64Predicate (projectInt64PredicatePlan)
import Int64PredicateLiteral (projectInt64PredicateLiteralPlan)
import IntArithmetic (projectArithmeticPlan)
import IntBit (projectIntBitPlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectOrderCasePlan, projectNeqCasePlan)
import IntShiftLiteral (projectIntShiftLiteralPlan)
import WordBit (projectWordBitPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordCast (projectWord2IntPlan, projectInt2WordPlan)
import WordComplement (projectWordComplementPlan)
import WordEquality (projectWordEqualityPlan)
import WordLiteral (projectWordLiteralPlan)
import WordOrder (projectWordOrderPlan)
import WordProject (projectWordPlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)
import IntArithmeticLiteral (projectIntArithmeticLiteralPlan)
import IntPredicate (projectPredicatePlan)
import IntPredicateLiteral (projectIntPredicateLiteralPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawLtLitInt64" "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

binaryMethod :: MethodSpec
binaryMethod = MethodSpec "hs/main/Main" "b7" 0 1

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
  ("name", JStr "rawLtLitInt64"), ("ns", JStr "v"), ("unit", JStr "main")]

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
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "ltInt64#" [var first, lit "1"]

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
project = projectInt64PredicateLiteralPlan wanted method docHash sourceHash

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

-- Each tuple gives a signed LCmp normalization, not a source rewrite.
operations :: [(String, Bool, String -> Op, Integer, Integer)]
operations = [("ltInt64#", False, OIflt, 1, 0), ("leInt64#", True, OIflt, 0, 1),
  ("gtInt64#", True, OIflt, 1, 0), ("geInt64#", False, OIflt, 0, 1),
  ("eqInt64#", False, OIfeq, 1, 0), ("neInt64#", False, OIfeq, 0, 1)]

expectedCode :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
expectedCode loads branch taken fall =
  [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ loads
  ++ [OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 4,
      OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2],
      OLdcLong taken, OLStore 4, OLabel "predicate_join" [0, 1, 2, 4]]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

literalEdges :: [Integer]
literalEdges = [-9223372036854775808, -3, -1, 0, 1, 3, 9223372036854775807]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical " ++ name ++ " literal " ++ show number ++ " left " ++ show leftLiteral,
    accepted doc (\plan -> pCode plan == expectedCode loads branch taken fall
      && length (pCode plan) == 24 && roundTrip plan))
  | (name, swap, branch, taken, fall) <- operations, number <- literalEdges,
    leftLiteral <- [False, True]
  , let doc = document name (if leftLiteral then [lit (show number), var first] else [var first, lit (show number)])
        leaves = if leftLiteral then [OLdcLong number, OLLoad 2] else [OLLoad 2, OLdcLong number]
        loads = if swap then reverse leaves else leaves]
  ++ [("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawLtLitInt64" "v"
          && pMethod plan == method
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False),
            ("binds", JArr [entry "ltInt64#" [var first, lit "1"]])]])]) roundTrip)
     ,("key order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("largest formal ordinal", accepted (alter (formalPath ++ [Key "id"])
          (put "ord" (JNum "2147483647"))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum "2147483647")) base)) roundTrip)
     ,("consistent renamed formal", accepted
          (alter (formalPath ++ [Key "id"]) (const second)
            (alter (operandPath ++ [Key "var"]) (const second) base)) roundTrip)
     ,("top ordinal retained at selection", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "ltInt64#" [var first, lit "1"], entry "ltInt64#" [lit "1", var first]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "ltInt64#" [var first, lit "1"])]])])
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
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "ltInt64#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
  , ("two formals still refuse even with direct literal body", alter rhsPath (put "args" (JArr [arg first, arg second])) base)
  , ("both literals refuse", document "ltInt64#" [lit "0", lit "-1"])
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "0")])) base)
  , ("capture", alter rhsPath (put "free" (JArr [first])) base)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("missing update", alter rhsPath (dropKey "update") base)
  , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int64"])) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "int64", JStr "int64"])) base)
  , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
  , ("old int64 closure refuses: StgRhsClosure result is [int]",
      alter rhsPath (put "type_reps" (JArr [JStr "int64"])) base)
  , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "int", JStr "int"])) base)
  , ("same-formal var/var refuses", document "ltInt64#" [var first, var first])
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "int8", "int32", "word64", "addr", "void", "float", "double"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int64", "word", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["plusInt64#", "subInt64#", "timesInt64#", "negateInt64#", "int64ToInt#",
          "<#", "<=#", ">#", ">=#", "==#", "/=#",
          "eqWord64#", "neWord64#", "ltWord64#", "plusWord64#",
          "andI#", "orI#", "+#", "-#", "*#", "quotInt#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("noncanonical/out-of-range literal " ++ show digits, document "ltInt64#" [var first, lit digits])
      | digits <- ["", "-", "+", "+0", "+1", "--1", "-+1", "+-1", "00", "01", "-00", "-01", "-0",
          " 1", "1 ", "1.0", "1e2", "1E0", "9223372036854775808", "-9223372036854775809",
          "9999999999999999999", "-9999999999999999999", "18446744073709551615",
          "99999999999999999999", replicate 21 '9', '-' : replicate 20 '9', "\x0661", "\xFF11", "1\n", "\t0"]]
  ++ [("literal type " ++ rep, document "ltInt64#" [var first,
        alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
      | rep <- ["word", "int", "int8", "word64", "float", "char"]]
  ++ [("literal structure " ++ label, document "ltInt64#" [var first, value])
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
twoArgWrapper = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawPredicateWrapper"))
  (alter rhsPath (put "args" (JArr [arg first, arg second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", global), ("args", JArr [var second])])) base))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused
      (projectInt64PredicateLiteralPlan wanted (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "b1x"]]
  ++ [("bad owner " ++ show owner, refused
        (projectInt64PredicateLiteralPlan wanted (method {mOwner = owner}) docHash sourceHash base))
     | owner <- ["", "java/lang/Object", "hs/main.Main"]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectInt64PredicateLiteralPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectInt64PredicateLiteralPlan wanted method docHash "not-a-hash" base))
     ,("unknown namespace", refused (projectInt64PredicateLiteralPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectInt64PredicateLiteralPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ,("two-argument app wrapper refuses", refused
        (projectInt64PredicateLiteralPlan (wanted {wwName = "rawPredicateWrapper"}) method docHash sourceHash twoArgWrapper))]

-- This interpreter follows physical instructions through all bank/local
-- transfers. Every target is a forward suffix, so arbitrary loops refuse.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan x y = go (pCode plan) [] [] (x, y)
  where
    targetCode label ops = case dropWhile (not . matches) ops of
      [] -> Left "missing forward label"
      suffix -> Right suffix
      where
        matches (OLabel name _) = name == label
        matches _ = False
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64)
       -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLdcLong n : ops) stack locals bank = go ops (Wide (fromInteger n) : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank =
      go ops (Wide (fst bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLCmp : ops) (Wide r : Wide l : stack) locals bank =
      go ops (Small (case compare l r of LT -> -1; EQ -> 0; GT -> 1) : stack) locals bank
    go (OIflt label : ops) (Small n : stack) locals bank
      | n < 0 = targetCode label ops >>= \suffix -> go suffix stack locals bank
      | otherwise = go ops stack locals bank
    go (OIfeq label : ops) (Small n : stack) locals bank
      | n == 0 = targetCode label ops >>= \suffix -> go suffix stack locals bank
      | otherwise = go ops stack locals bank
    go (OGoto label : ops) stack locals bank = targetCode label ops >>= \suffix -> go suffix stack locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, yBank) =
      go ops stack locals (n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

reference :: String -> Integer -> Integer -> Either String Bool
reference name x y = case name of
  "ltInt64#" -> Right (x < y)
  "leInt64#" -> Right (x <= y)
  "gtInt64#" -> Right (x > y)
  "geInt64#" -> Right (x >= y)
  "eqInt64#" -> Right (x == y)
  "neInt64#" -> Right (x /= y)
  _ -> Left "unknown reference predicate"

edgeInputs :: [Int64]
edgeInputs = [minBound, minBound + 1, -3, -1, 0, 1, 3, maxBound - 1, maxBound]

modelChecks :: [(String, Bool)]
modelChecks =
  [("Integer model " ++ name ++ " literal " ++ show number ++ " left " ++ show leftLiteral ++ " input " ++ show x,
    accepted doc (\plan -> case reference name left right of
      Right truth -> runPlan plan x 91 == Right (if truth then 1 else 0, 91)
      Left _ -> False))
  | (name, _, _, _, _) <- operations, number <- literalEdges,
    leftLiteral <- [False, True], x <- edgeInputs
  , let doc = document name (if leftLiteral then [lit (show number), var first] else [var first, lit (show number)])
        left = if leftLiteral then number else toInteger x
        right = if leftLiteral then toInteger x else number]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    ,("slot limit refuses", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    ,("category-two split refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    ,("upper-half load refuses", refused (validatePlan (plan {pCode = map (\instruction ->
        if instruction == OLLoad 2 then OLLoad 3 else instruction) (pCode plan)})))
    ,("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    ,("taken scope cannot claim result", refused (validatePlan (plan {pCode = map badTaken (pCode plan)})))
    ,("join scope must carry result", refused (validatePlan (plan {pCode = map badJoin (pCode plan)})))
    ,("backward branch refuses", refused (validatePlan (plan {pCode = map backward (pCode plan)})))
    ,("LCmp must be consumed", refused (validatePlan (plan {pCode = concatMap (\instruction ->
        if instruction == OLCmp then [OLCmp, OLdcInt 0] else [instruction]) (pCode plan)})))
    ,("instruction limit refuses", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ,("wrong return status refuses", refused (validatePlan (plan {pCode = reverse (OIReturn : OLdcInt 1 : drop 2 (reverse (pCode plan)))})))
    ,("old v1 gate", aGate (pAdmission plan) == planGate && roundTrip plan)
    ,("unknown future gate typed refusal", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = "native-plan-v99"}})))]
  where
    badTaken (OLabel "predicate_taken" _) = OLabel "predicate_taken" [0, 1, 2, 4]
    badTaken instruction = instruction
    badJoin (OLabel "predicate_join" _) = OLabel "predicate_join" [0, 1, 2]
    badJoin instruction = instruction
    backward (OGoto _) = OGoto "entry"
    backward instruction = instruction

crossLaneChecks :: [(String, Bool)]
crossLaneChecks =
  [("existing lane refuses unary Int64 predicates " ++ name,
    all (\doc -> accepted doc roundTrip && oldRefuses doc) unarySamples)
  | (name, oldRefuses) <- oldLanes]
  ++ [("existing binary Int64 predicate retained " ++ name,
      refused (project doc) && case projectInt64PredicatePlan wanted binaryMethod docHash sourceHash doc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
     | (name, _, _, _, _) <- operations
     , let doc = alter rhsPath (put "args" (JArr [arg first, arg second]))
            (document name [var first, var second])]
  ++ [("existing unary Int literal retained " ++ name,
      refused (project doc) && case projectIntPredicateLiteralPlan wanted method docHash sourceHash doc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
     | (name, _, _, _, _) <- intOperations
     , let doc = alter (bodyPath ++ [Key "op"]) (put "name" (JStr name))
            (alter (bodyPath ++ [Key "args", Index 1, Key "lit"]) (put "type" (JStr "int"))
              (alter rhsPath (put "type_reps" (JArr [JStr "int"]))
                (alter formalPath (put "reps" (JArr [JStr "int"]))
                  (document "ltInt64#" [var first, lit "3"]))))]

  where
    unarySamples = [document name (if leftLiteral then [lit "-3", var first] else [var first, lit "3"])
      | (name, _, _, _, _) <- operations, leftLiteral <- [False, True]]
    intOperations :: [(String, Bool, String -> Op, Integer, Integer)]
    intOperations = [("<#", False, OIflt, 1, 0), ("<=#", True, OIflt, 0, 1),
      (">#", True, OIflt, 1, 0), (">=#", False, OIflt, 0, 1),
      ("==#", False, OIfeq, 1, 0), ("/=#", False, OIfeq, 0, 1)]
    -- Call the frozen projectors, not a router that will later include this
    -- new family. Shared route integration therefore cannot invert the test.
    oldLanes :: [(String, JVal -> Bool)]
    oldLanes =
      [("LT", \doc -> refused (projectMvpWorker wanted binaryMethod docHash sourceHash doc))
      ,("Eq", \doc -> refused (projectEqualWorker wanted binaryMethod docHash sourceHash doc))
      ,("Arithmetic", \doc -> refused (projectArithmeticPlan wanted binaryMethod docHash sourceHash doc))
      ,("Predicate", \doc -> refused (projectPredicatePlan wanted binaryMethod docHash sourceHash doc))
      ,("Chain", \doc -> refused (projectChainPlan wanted binaryMethod docHash sourceHash doc))
      ,("ChainThree", \doc -> refused (projectChainThreePlan wanted binaryMethod docHash sourceHash doc))
      ,("OrderCase", \doc -> refused (projectOrderCasePlan wanted binaryMethod docHash sourceHash doc))
      ,("NeqCase", \doc -> refused (projectNeqCasePlan wanted binaryMethod docHash sourceHash doc))
      ,("Negate", \doc -> refused (projectNegatePlan wanted method docHash sourceHash doc))
      ,("Word", \doc -> refused (projectWordPlan wanted binaryMethod docHash sourceHash doc))
      ,("Complement", \doc -> refused (projectWordComplementPlan wanted method docHash sourceHash doc))
      ,("WordLiteral", \doc -> refused (projectWordLiteralPlan wanted method docHash sourceHash doc))
      ,("Word2Int", \doc -> refused (projectWord2IntPlan wanted method docHash sourceHash doc))
      ,("Int2Word", \doc -> refused (projectInt2WordPlan wanted method docHash sourceHash doc))
      ,("WordBit", \doc -> refused (projectWordBitPlan wanted binaryMethod docHash sourceHash doc))
      ,("WordBitLiteral", \doc -> refused (projectWordBitLiteralPlan wanted method docHash sourceHash doc))
      ,("IntBit", \doc -> refused (projectIntBitPlan wanted binaryMethod docHash sourceHash doc))
      ,("IntBitLiteral", \doc -> refused (projectIntBitLiteralPlan wanted method docHash sourceHash doc))
      ,("Int64ToInt", \doc -> refused (projectInt64ToIntPlan wanted method docHash sourceHash doc))
      ,("IntShiftLiteral", \doc -> refused (projectIntShiftLiteralPlan wanted method docHash sourceHash doc))
      ,("WordShiftLiteral", \doc -> refused (projectWordShiftLiteralPlan wanted method docHash sourceHash doc))
      ,("WordEquality", \doc -> refused (projectWordEqualityPlan wanted binaryMethod docHash sourceHash doc))
      ,("WordOrder", \doc -> refused (projectWordOrderPlan wanted binaryMethod docHash sourceHash doc))
      ,("IntArithmeticLiteral", \doc -> refused (projectIntArithmeticLiteralPlan wanted method docHash sourceHash doc))]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ crossLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Int64PredicateLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
