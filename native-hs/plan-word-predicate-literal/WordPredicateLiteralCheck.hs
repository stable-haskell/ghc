-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused unary Word# predicate-literal admission and physical-plan controls.
-- Synthetic models are NOT captured frontend output or native/JVM oracles.
-- Original full-document validation, hashes and actual target binding remain
-- caller prerequisites. Fresh fixture shape/native/JAR execution is UNRUN.
-- Strict pinned GHC -Wall -Werror, base, and existing module import paths:
-- plan-word-predicate-literal, plan-word-order, plan-word-equality,
-- plan-word-bit-literal, plan-word-literal, plan-word, plan-model,
-- jstg-reader, jstg-lowerer, worker-encoder. No new library or alternate
-- validation/lowering pipeline.
module Main (main) where

import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Word (Word64)
import WordPredicateLiteral (projectWordPredicateLiteralPlan)
import WordOrder (projectWordOrderPlan)
import WordEquality (projectWordEqualityPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawEqLitW" "v"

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
  ("name", JStr "rawEqLitW"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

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
base = document "eqWord#" [var first, lit "18446744073709551615"]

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
project = projectWordPredicateLiteralPlan wanted method docHash sourceHash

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
-- unary bank0 input, cat-2 local intervals, LONG 0/1 result bank0, explicit
-- forward branches and RETURN. Equality is unbiased; order arms bias both
-- sides; gtWord#/leWord# swap physical operand order.
expectedCode :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
expectedCode loads branch taken fall =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ]
  ++ loads
  ++ [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 4
     , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2]
     , OLdcLong taken, OLStore 4, OLabel "predicate_join" [0, 1, 2, 4] ]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

-- Unsigned mathematical values paired with their exact signed OLdcLong
-- encoding. These fixed endpoints do not come from the projector parser.
-- Both high-bit boundaries and both literal positions are covered.
literalEdges :: [(Integer, Integer)]
literalEdges = [(0, 0), (1, 1), (9223372036854775807, 9223372036854775807),
  (9223372036854775808, -9223372036854775808), (18446744073709551615, -1),
  (9223372036854775809, -9223372036854775807), (81985529216486895, 81985529216486895)]

-- Per operation: branch constructor, taken/fall LONG results, whether the
-- physical operand order swaps the source order, and whether both sides
-- carry the unsigned-order bias.
specs :: [(String, (String -> Op), Integer, Integer, Bool, Bool)]
specs = [("eqWord#", OIfeq, 1, 0, False, False), ("neWord#", OIfeq, 0, 1, False, False),
  ("ltWord#", OIflt, 1, 0, False, True), ("leWord#", OIflt, 0, 1, True, True),
  ("gtWord#", OIflt, 1, 0, True, True), ("geWord#", OIflt, 0, 1, False, True)]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("literal physical " ++ name ++ " " ++ show number ++ " position " ++ show leftLiteral,
      accepted (document name (if leftLiteral then [lit digits, var first] else [var first, lit digits]))
        (\plan -> pCode plan == expectedCode physical branch taken fall
          && length (pCode plan) == 22 + length physical && roundTrip plan))
  | (name, branch, taken, fall, swapped, biased) <- specs
  , (number, signed) <- literalEdges, let digits = show number
  , leftLiteral <- [False, True]
  , let varSide = [OLLoad 2]
        litSide = [OLdcLong signed]
        bias side = if biased then side ++ [OLdcLong (-9223372036854775808), OLAdd] else side
        sourceLeft = bias (if leftLiteral then litSide else varSide)
        sourceRight = bias (if leftLiteral then varSide else litSide)
        physical = if swapped then sourceRight ++ sourceLeft else sourceLeft ++ sourceRight ]
  ++ [("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawEqLitW" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry "eqWord#" [var first, lit "1"]])]])]) roundTrip)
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
      [entry "eqWord#" [var first, lit "1"], entry "neWord#" [lit "1", var first]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "eqWord#" [var first, lit "1"])]])])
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
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "eqWord#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
  , ("two formals still refuse even with direct literal body", alter rhsPath (put "args" (JArr [arg first, arg second])) base)
  , ("both literals refuse", document "eqWord#" [lit "0", lit "18446744073709551615"])
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "0")])) base)
  , ("capture", alter rhsPath (put "free" (JArr [first])) base)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("missing update", alter rhsPath (dropKey "update") base)
  , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word"])) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "word", JStr "word"])) base)
  , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
  , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "int", JStr "int"])) base)
  , ("same-formal var/var refuses", document "ltWord#" [var first, var first])
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  , ("different global ordinals still ambiguous", JObj [("bindings", JArr
      [entry "eqWord#" [var first, lit "1"], alter [Key "binder", Key "id"]
        (put "ord" (JNum "1")) (entry "eqWord#" [var first, lit "1"]])])])
  , ("global ordinal is canonical", alter (bindingPath ++ [Key "binder", Key "id"])
      (put "ord" (JNum "01")) base)
  , ("noncanonical literal on left", document "neWord#" [lit "00", var first])
  , ("out-of-range literal on left", document "neWord#" [lit "18446744073709551616", var first])
  , ("left literal extra key", document "neWord#"
      [alter [Key "lit"] (put "extra" JNull) (lit "1"), var first])
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int8", "int32", "int64", "word64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["and#", "or#", "xor#", "negateInt#", "not#",
          "plusWord#", "minusWord#", "timesWord#", "quotWord#", "remWord#",
          "<#", "<=#", ">#", ">=#", "==#", "/=#", "+#", "-#", "*#",
          "word2Int#", "int2Word#", "uncheckedShiftL#", "uncheckedShiftRL#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("noncanonical/out-of-range literal " ++ show digits, document "gtWord#" [var first, lit digits])
      | digits <- ["", "-1", "+1", "00", "01", "-0", " 1", "1 ", "1.0", "1e2", "1E0",
          "18446744073709551616", "99999999999999999999", replicate 21 '9', "\x0661", "1\n", "\t0"]]
  ++ [("literal type " ++ rep, document "gtWord#" [var first,
        alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
      | rep <- ["int", "int8", "int64", "word64", "float", "char"]]
  ++ [("literal structure " ++ label, document "gtWord#" [var first, value])
      | (label, value) <-
          [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (lit "1"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "1"))
          ,("missing value", alter [Key "lit"] (dropKey "value") (lit "1"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (lit "1"))
          ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (lit "1"))
          ,("not object", JObj [("lit", JStr "1")])]]
-- Every admitted operation refuses the same-shape both-literal and
-- same-formal bodies.
  ++ [("both literals refuse " ++ name, document name [lit "0", lit "18446744073709551615"])
      | name <- ["neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"]]
  ++ [("same-formal var/var refuses " ++ name, document name [var first, var first])
      | name <- ["eqWord#", "neWord#", "leWord#", "gtWord#", "geWord#"]]

-- A synthetic two-formal app wrapper remains outside the unary direct gate.
-- This is a refusal model, not a claim about a captured compiler worker name.
twoArgWrapper :: JVal
twoArgWrapper = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawPredicateLitWrapper"))
  (alter rhsPath (put "args" (JArr [arg first, arg second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", global), ("args", JArr [var second])])) base))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused
      (projectWordPredicateLiteralPlan wanted (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "b1x"]]
  ++ [("bad owner " ++ show owner, refused
        (projectWordPredicateLiteralPlan wanted (method {mOwner = owner}) docHash sourceHash base))
     | owner <- ["", "java/lang/Object", "hs/main.Main"]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectWordPredicateLiteralPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectWordPredicateLiteralPlan wanted method docHash "not-a-hash" base))
     ,("unknown namespace", refused (projectWordPredicateLiteralPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectWordPredicateLiteralPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ,("two-argument app wrapper refuses", refused
        (projectWordPredicateLiteralPlan (wanted {wwName = "rawPredicateLitWrapper"}) method docHash sourceHash twoArgWrapper))]

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name | (name, _, _, _, _, _) <- specs]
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
        , (name ++ " taken label cannot claim uninitialized result", refused (validatePlan (plan
          {pCode = map (\operation -> case operation of
            OLabel "predicate_taken" _ -> OLabel "predicate_taken" [0, 1, 2, 4]
            _ -> operation) (pCode plan)})))
        , (name ++ " join label must retain result initialization", refused (validatePlan (plan
          {pCode = map (\operation -> case operation of
            OLabel "predicate_join" _ -> OLabel "predicate_join" [0, 1, 2]
            _ -> operation) (pCode plan)})))
        , (name ++ " missing target refuses", refused (validatePlan (plan
          {pCode = map (\operation -> case operation of
            OIflt _ -> OIflt "missing"
            OIfeq _ -> OIfeq "missing"
            _ -> operation) (pCode plan)})))
        , (name ++ " backward branch refuses", refused (validatePlan (plan
          {pCode = map (\operation -> case operation of
            OGoto _ -> OGoto "entry"
            _ -> operation) (pCode plan)})))
        , (name ++ " LCmp stack type is required", refused (validatePlan (plan
            {pCode = filter (/= OLCmp) (pCode plan)})))
        ]

-- Interpret the FULL emitted physical traffic with signed Int64 operations.
-- The expected value below instead uses unsigned Word64 and unbounded
-- Integer comparisons. A distinct sentinel bank word detects accidental
-- bank reads/writes; the exact code assertion separately forbids all
-- non-bank0 accesses. Only forward targets in the remaining suffix are
-- interpreted, so the small model terminates without trusting a mutable
-- program counter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Word64 -> Either String (Word64, Word64)
runPlan plan x = go (pCode plan) [] [] (x, 91)
  where
    targetCode :: String -> [Op] -> Either String [Op]
    targetCode label ops = case dropWhile (not . matches) ops of
      [] -> Left "missing forward label"
      suffix -> Right suffix
      where
        matches (OLabel name _) = name == label
        matches _ = False
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Word64, Word64)
       -> Either String (Word64, Word64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLdcLong n : ops) stack locals bank = go ops (Wide (fromInteger n) : stack) locals bank
    go (OLALoad : ops) (Small n : BankValue : stack) locals bank
      | n == 0 = go ops (Wide (fromIntegral (fst bank)) : stack) locals bank
      | n == 1 = go ops (Wide (fromIntegral (snd bank)) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLAdd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l + r) : stack) locals bank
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
      go ops stack locals (fromIntegral n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

edgeInputs :: [Word64]
edgeInputs = [0, 1, 2, 3, 7, 13, 21, 9223372036854775807,
  9223372036854775808, 9223372036854775809, maxBound - 1, maxBound,
  0xaaaaaaaaaaaaaaaa, 0x5555555555555555, 0x0123456789abcdef, 0xfedcba9876543210]

modelChecks :: [(String, Bool)]
modelChecks =
  [("unsigned model " ++ name ++ " " ++ show number ++ " left " ++ show leftLiteral ++ " input " ++ show x,
    let truth = wordCompare (fromInteger left) (fromInteger right)
    in truth == integerCompare left right
      && accepted doc (\plan -> runPlan plan x == Right (if truth then 1 else 0, 91)))
  | (name, wordCompare, integerCompare) <- comparisons
  , (number, _) <- literalEdges
  , leftLiteral <- [False, True], x <- edgeInputs
  , let doc = document name (if leftLiteral then [lit (show number), var first] else [var first, lit (show number)])
        left = if leftLiteral then number else toInteger x
        right = if leftLiteral then toInteger x else number]
  where
    comparisons :: [(String, Word64 -> Word64 -> Bool, Integer -> Integer -> Bool)]
    comparisons = [("eqWord#", (==), (==)), ("neWord#", (/=), (/=)),
      ("ltWord#", (<), (<)), ("leWord#", (<=), (<=)), ("gtWord#", (>), (>)),
      ("geWord#", (>=), (>=))]

withoutBias :: Int -> Plan -> Plan
withoutBias target plan = plan {pCode = replace 0 (pCode plan)}
  where
    replace :: Int -> [Op] -> [Op]
    replace _ [] = []
    replace index (OLdcLong n : rest) | n == -9223372036854775808 =
      OLdcLong (if index == target then 0 else n) : replace (index + 1) rest
    replace index (operation : rest) = operation : replace index rest

biasChecks :: [(String, Bool)]
biasChecks =
  [("unsigned maxBound < 1 is false", accepted (document "ltWord#" [var first, lit "1"])
      (\plan -> runPlan plan maxBound == Right (0, 91)))
  ,("unsigned 2 < maxBound is true", accepted (document "ltWord#" [var first, lit "18446744073709551615"])
      (\plan -> runPlan plan 2 == Right (1, 91)))
  ,("unsigned highbit > highbit-1 is true", accepted (document "gtWord#" [var first, lit "9223372036854775807"])
      (\plan -> runPlan plan 9223372036854775808 == Right (1, 91)))
  ,("unsigned highbit <= highbit-1 is false", accepted (document "leWord#" [lit "9223372036854775808", var first])
      (\plan -> runPlan plan 9223372036854775807 == Right (0, 91)))
  ,("unsigned maxBound == maxBound is true", accepted (document "eqWord#" [var first, lit "18446744073709551615"])
      (\plan -> runPlan plan maxBound == Right (1, 91)))
  ,("unsigned 0 /= maxBound is true", accepted (document "neWord#" [lit "18446744073709551615", var first])
      (\plan -> runPlan plan 0 == Right (1, 91)))
  ,("left bias is necessary", accepted (document "ltWord#" [var first, lit "1"])
      (\plan -> let bad = withoutBias 0 plan in
        validatePlan bad == Right () && runPlan plan 0 == Right (1, 91) && runPlan bad 0 == Right (0, 91)))
  ,("right bias is necessary", accepted (document "ltWord#" [var first, lit "1"])
      (\plan -> let bad = withoutBias 1 plan in
        validatePlan bad == Right () && runPlan plan 2 == Right (0, 91) && runPlan bad 2 == Right (1, 91)))
  ,("unsigned highbit >= highbit-1 is true", accepted (document "geWord#" [var first, lit "9223372036854775807"])
      (\plan -> runPlan plan 9223372036854775808 == Right (1, 91)))
  ,("unsigned highbit-1 >= highbit is false", accepted (document "geWord#" [var first, lit "9223372036854775808"])
      (\plan -> runPlan plan 9223372036854775807 == Right (0, 91)))
  ,("unsigned maxBound >= maxBound is true", accepted (document "geWord#" [var first, lit "18446744073709551615"])
      (\plan -> runPlan plan maxBound == Right (1, 91)))
  ,("unsigned maxBound >= maxBound literal-left is true", accepted (document "geWord#" [lit "18446744073709551615", var first])
      (\plan -> runPlan plan maxBound == Right (1, 91)))
  ,("unsigned literal-left 2 >= 3 is false", accepted (document "geWord#" [lit "2", var first])
      (\plan -> runPlan plan 3 == Right (0, 91)))
  ,("ge left bias is necessary", accepted (document "geWord#" [var first, lit "1"])
      (\plan -> let bad = withoutBias 0 plan in
        validatePlan bad == Right () && runPlan plan 0 == Right (0, 91) && runPlan bad 0 == Right (1, 91)))
  ,("ge right bias is necessary", accepted (document "geWord#" [var first, lit "1"])
      (\plan -> let bad = withoutBias 1 plan in
        validatePlan bad == Right () && runPlan plan 9223372036854775808 == Right (1, 91)
          && runPlan bad 9223372036854775808 == Right (0, 91)))]

-- The unary predicate uses the ORIGINAL v1 vocabulary. Later gates also
-- retain those old ops; an unknown gate may parse old ops structurally but
-- fails typed use.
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
  | (name, _, _, _, _, _) <- specs]

-- Related lanes keep their original shapes. No parent-route or T1 transport
-- edits are required here: these controls call the existing pure gates.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks =
  [("binary word order retained " ++ name, refused (project doc)
      && case projectWordOrderPlan wanted binaryMethod docHash sourceHash doc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
  | name <- ["ltWord#", "leWord#", "gtWord#", "geWord#"]
  , let doc = alter rhsPath (put "args" (JArr [arg first, arg second]))
          (document name [var first, var second])]
  ++ [("binary word equality retained " ++ name, refused (project doc)
        && case projectWordEqualityPlan wanted binaryMethod docHash sourceHash doc of
          Right plan -> validatePlan plan == Right ()
          Left _ -> False)
     | name <- ["eqWord#", "neWord#"]
     , let doc = alter rhsPath (put "args" (JArr [arg first, arg second]))
             (document name [var first, var second])]
  ++ [("unary word bit-literal retained and#", refused (project doc)
        && case projectWordBitLiteralPlan wanted method docHash sourceHash doc of
          Right plan -> validatePlan plan == Right ()
          Left _ -> False)
     | let doc = alter rhsPath (put "type_reps" (JArr [JStr "word"]))
             (alter bodyPath (put "result_reps" (JArr [JStr "word"]))
               (document "and#" [var first, lit "1"]))]
  ++ [("unary word arithmetic-literal retained plusWord#", refused (project doc)
        && case projectWordLiteralPlan wanted method docHash sourceHash doc of
          Right plan -> validatePlan plan == Right ()
          Left _ -> False)
     | let doc = alter rhsPath (put "type_reps" (JArr [JStr "word"]))
             (alter bodyPath (put "result_reps" (JArr [JStr "word"]))
               (document "plusWord#" [var first, lit "1"]))]
  ++ [("unary predicate separate " ++ name ++ " left " ++ show leftLiteral ++ " from " ++ lane,
        accepted doc roundTrip && rejected)
     | (name, _, _, _, _, _) <- specs, leftLiteral <- [False, True]
     , let doc = document name (if leftLiteral then [lit "18446744073709551615", var first] else [var first, lit "1"])
     , (lane, rejected) <-
         [("WordOrder", refused (projectWordOrderPlan wanted binaryMethod docHash sourceHash doc))
         ,("WordEquality", refused (projectWordEqualityPlan wanted binaryMethod docHash sourceHash doc))
         ,("WordBitLiteral", refused (projectWordBitLiteralPlan wanted method docHash sourceHash doc))
         ,("WordLiteral", refused (projectWordLiteralPlan wanted method docHash sourceHash doc))
         ,("WordProject", refused (projectWordPlan wanted binaryMethod docHash sourceHash doc))]]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ biasChecks ++ gateChecks ++ crossLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordPredicateLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
