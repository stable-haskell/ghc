-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused unary Char# predicate-literal admission and physical-plan controls.
-- Synthetic models are NOT captured frontend output or native/JVM oracles.
-- Original full-document validation, hashes and actual target binding remain
-- caller prerequisites. Fresh fixture shape/native/JAR execution is UNRUN.
-- Strict pinned GHC -Wall -Werror, base, and existing module import paths:
-- plan-char-predicate-literal, plan-char-predicate, plan-model,
-- jstg. No new library or alternate
-- validation/lowering pipeline.
module Main (main) where

import CharPredicate (projectCharPredicatePlan)
import CharPredicateLiteral (projectCharPredicateLiteralPlan)
import Data.Int (Int64)
import Data.List (isInfixOf)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawEqLitC" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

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
  ("name", JStr "rawEqLitC"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit codepoint = JObj [("lit", JObj
  [("l", JStr "char"), ("value", JStr codepoint)])]

numberLit :: String -> String -> JVal
numberLit rep digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr rep), ("value", JStr digits)])]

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
base = document "eqChar#" [var first, lit "65"]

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
project = projectCharPredicateLiteralPlan wanted method docHash sourceHash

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
-- forward branches and RETURN. Equality is unbiased (neChar# the same
-- branch with inverted arms); the ordered four bias both sides with the
-- wrapped -2^63 addition first, gt/le comparing biased right against
-- biased left.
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

-- Unicode scalar edges as decimal spellings: NUL, ASCII, Latin-1, BMP,
-- surrogate edges (D7FF/E000 admit), non-BMP and max scalar. Both literal
-- positions are covered. These fixed code points do not come from the
-- projector parser.
literalEdges :: [Integer]
literalEdges = [0, 1, 65, 127, 128, 255, 256, 2047, 2048, 55295,
  57344, 65535, 65536, 1114111]

-- Per operation: branch constructor, taken/fall LONG results, whether both
-- sides carry the unsigned-order bias, and whether the biased lanes are
-- swapped. The ordered polarity map matches the parent two-var lane
-- exactly: lt/ge compare biased left against biased right, gt/le biased
-- right against biased left; ne reuses the unbiased equality branch with
-- inverted taken/fall arms.
specs :: [(String, (String -> Op), Integer, Integer, Bool, Bool)]
specs = [("eqChar#", OIfeq, 1, 0, False, False), ("neChar#", OIfeq, 0, 1, False, False),
  ("ltChar#", OIflt, 1, 0, True, False), ("gtChar#", OIflt, 1, 0, True, True),
  ("leChar#", OIflt, 0, 1, True, True), ("geChar#", OIflt, 0, 1, True, False)]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("literal physical " ++ name ++ " " ++ show number ++ " position " ++ show leftLiteral,
      accepted (document name (if leftLiteral then [lit digits, var first] else [var first, lit digits]))
        (\plan -> pCode plan == expectedCode physical branch taken fall
          && length (pCode plan) == 22 + length physical && roundTrip plan))
  | (name, branch, taken, fall, biased, swapped) <- specs
  , number <- literalEdges, let digits = show number
  , leftLiteral <- [False, True]
  , let varSide = [OLLoad 2]
        litSide = [OLdcLong number]
        bias side = if biased then side ++ [OLdcLong (-9223372036854775808), OLAdd] else side
        sourceLeft = bias (if leftLiteral then litSide else varSide)
        sourceRight = bias (if leftLiteral then varSide else litSide)
        physical = if swapped then sourceRight ++ sourceLeft else sourceLeft ++ sourceRight ]
  ++ [("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawEqLitC" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry "eqChar#" [var first, lit "65"]])]])]) roundTrip)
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
      [entry "eqChar#" [var first, lit "65"], entry "ltChar#" [lit "65", var first]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "eqChar#" [var first, lit "65"])]])])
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
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "eqChar#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "65"])) base)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
  , ("two formals still refuse even with direct literal body", alter rhsPath (put "args" (JArr [arg first, arg second])) base)
  , ("both literals refuse", document "eqChar#" [lit "0", lit "1114111"])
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
  , ("same-formal var/var refuses", document "ltChar#" [var first, var first])
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  , ("different global ordinals still ambiguous", JObj [("bindings", JArr
      [entry "eqChar#" [var first, lit "65"], alter [Key "binder", Key "id"]
        (put "ord" (JNum "1")) (entry "eqChar#" [var first, lit "65"])])])
  , ("global ordinal is canonical", alter (bindingPath ++ [Key "binder", Key "id"])
      (put "ord" (JNum "01")) base)
  , ("noncanonical literal on left", document "ltChar#" [lit "00", var first])
  , ("out-of-range literal on left", document "ltChar#" [lit "1114112", var first])
  , ("surrogate literal on left", document "ltChar#" [lit "55296", var first])
  , ("surrogate literal max on right", document "eqChar#" [var first, lit "57343"])
  , ("left literal extra key", document "ltChar#"
      [alter [Key "lit"] (put "extra" JNull) (lit "65"), var first])
  , ("number literal refuses", document "eqChar#" [var first, numberLit "word" "65"])
  , ("int literal refuses", document "eqChar#" [var first, numberLit "int" "65"])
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
      | operation <- ["ord#", "chr#", "eqWord#", "ltWord#",
          "<#", "<=#", ">#", ">=#", "==#", "/=#", "+#", "-#", "*#",
          "and#", "word2Int#", "int2Word#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("non-scalar literal " ++ show digits, document "ltChar#" [var first, lit digits])
      | digits <- ["", "-1", "+1", "00", "01", "-0", " 65", "65 ", "65.0", "6e1",
          "55296", "56064", "57343", "1114112", "9999999", "10000000", replicate 21 '9', "1\n", "\t0"]]
  ++ [("literal kind " ++ label, document "ltChar#" [var first, value])
      | (label, value) <-
          [("string tag", alter [Key "lit"] (put "l" (JStr "string")) (lit "65"))
          ,("number tag", alter [Key "lit"] (put "l" (JStr "number")) (lit "65"))
          ,("typed char", alter [Key "lit"] (put "type" (JStr "char")) (lit "65"))
          ,("numeric JSON value", alter [Key "lit"] (put "value" (JNum "65")) (lit "65"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "65"))
          ,("missing value", alter [Key "lit"] (dropKey "value") (lit "65"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "66")) (lit "65"))
          ,("not object", JObj [("lit", JStr "65")])]]
-- Every admitted operation refuses the same-shape both-literal and
-- same-formal bodies.
  ++ [("both literals refuse " ++ name, document name [lit "0", lit "1114111"])
      | name <- ["eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"]]
  ++ [("same-formal var/var refuses " ++ name, document name [var first, var first])
      | name <- ["eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"]]

-- A synthetic two-formal app wrapper remains outside the unary direct gate.
-- This is a refusal model, not a claim about a captured compiler worker name.
twoArgWrapper :: JVal
twoArgWrapper = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawPredicateLitWrapper"))
  (alter rhsPath (put "args" (JArr [arg first, arg second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", global), ("args", JArr [var second])])) base))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused
      (projectCharPredicateLiteralPlan wanted (method {msName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "b1x"]]
  ++ [("bad bank " ++ show (x, y), refused
        (projectCharPredicateLiteralPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
     | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)]]
  ++ [("bad owner " ++ show owner, refused
        (projectCharPredicateLiteralPlan wanted (method {msOwner = owner}) docHash sourceHash base))
     | owner <- ["", "java/lang/Object", "hs/main.Main"]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectCharPredicateLiteralPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectCharPredicateLiteralPlan wanted method docHash "not-a-hash" base))
     ,("unknown namespace", refused (projectCharPredicateLiteralPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectCharPredicateLiteralPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ,("two-argument app wrapper refuses", refused
        (projectCharPredicateLiteralPlan (wanted {wwName = "rawPredicateLitWrapper"}) method docHash sourceHash twoArgWrapper))]

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name | (name, _, _, _, _, _) <- specs]
  where
    checks name = case project (document name [var first, lit "65"]) of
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
-- The expected value below instead uses exact Integer code-point
-- comparisons. A distinct sentinel bank word detects accidental
-- bank reads/writes; the exact code assertion separately forbids all
-- non-bank0 accesses. Only forward targets in the remaining suffix are
-- interpreted, so the small model terminates without trusting a mutable
-- program counter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Integer -> Either String (Integer, Integer)
runPlan plan x = go (pCode plan) [] [] (x, 91)
  where
    targetCode :: String -> [Op] -> Either String [Op]
    targetCode label ops = case dropWhile (not . matches) ops of
      [] -> Left "missing forward label"
      suffix -> Right suffix
      where
        matches (OLabel name _) = name == label
        matches _ = False
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Integer, Integer)
       -> Either String (Integer, Integer)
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

-- NUL, ASCII, Latin-1, BMP, surrogate edges (as INPUTS only, never as
-- literals), non-BMP and max-Unicode inputs.
edgeInputs :: [Integer]
edgeInputs = [0, 1, 65, 127, 128, 255, 256, 2047, 2048, 55295,
  55296, 57343, 57344, 65535, 65536, 1114111]

modelChecks :: [(String, Bool)]
modelChecks =
  [("model " ++ name ++ " " ++ show number ++ " left " ++ show leftLiteral ++ " input " ++ show x,
    let truth = compareOp (fromInteger left) (fromInteger right)
    in truth == integerCompare left right
      && accepted doc (\plan -> runPlan plan x == Right (if truth then 1 else 0, 91)))
  | (name, compareOp, integerCompare) <- comparisons
  , number <- literalEdges
  , leftLiteral <- [False, True], x <- edgeInputs
  , let doc = document name (if leftLiteral then [lit (show number), var first] else [var first, lit (show number)])
        left = if leftLiteral then number else x
        right = if leftLiteral then x else number]
  where
    comparisons :: [(String, Integer -> Integer -> Bool, Integer -> Integer -> Bool)]
    comparisons = [("eqChar#", (==), (==)), ("neChar#", (/=), (/=)),
      ("ltChar#", (<), (<)), ("leChar#", (<=), (<=)),
      ("gtChar#", (>), (>)), ("geChar#", (>=), (>=))]

-- The biased signed lcmp must agree with unsigned code-point order on
-- NUL/non-BMP/max-scalar boundaries, in both operand positions.
boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [("NUL below ASCII literal", accepted (document "ltChar#" [var first, lit "65"])
      (\plan -> runPlan plan 0 == Right (1, 91)))
  ,("ASCII above NUL literal-left", accepted (document "ltChar#" [lit "0", var first])
      (\plan -> runPlan plan 65 == Right (1, 91)))
  ,("non-BMP above BMP literal refuses", accepted (document "ltChar#" [var first, lit "65535"])
      -- 65536 < 65535 is False: the biased lcmp agrees with unsigned order
      -- here, matching the "model ltChar# 65535 left False input 65536" leg.
      (\plan -> runPlan plan 65536 == Right (0, 91)))
  ,("BMP below non-BMP literal-left", accepted (document "ltChar#" [lit "65536", var first])
      (\plan -> runPlan plan 65535 == Right (0, 91)))
  ,("max scalar reflexive eq", accepted (document "eqChar#" [var first, lit "1114111"])
      (\plan -> runPlan plan 1114111 == Right (1, 91)))
  ,("max scalar below max literal-left", accepted (document "ltChar#" [lit "1114111", var first])
      (\plan -> runPlan plan 1114111 == Right (0, 91)))
  ,("eq NUL literal-left", accepted (document "eqChar#" [lit "0", var first])
      (\plan -> runPlan plan 0 == Right (1, 91)))
  ,("lt surrogate-edge input against BMP literal", accepted (document "ltChar#" [var first, lit "57344"])
      (\plan -> runPlan plan 55296 == Right (1, 91)))
  ,("max scalar reflexive ne", accepted (document "neChar#" [var first, lit "1114111"])
      (\plan -> runPlan plan 1114111 == Right (0, 91)))
  ,("ne NUL literal-left mismatch", accepted (document "neChar#" [lit "0", var first])
      (\plan -> runPlan plan 65 == Right (1, 91)))
  ,("le NUL below ASCII literal", accepted (document "leChar#" [var first, lit "65"])
      (\plan -> runPlan plan 0 == Right (1, 91)))
  ,("le max scalar reflexive", accepted (document "leChar#" [var first, lit "1114111"])
      (\plan -> runPlan plan 1114111 == Right (1, 91)))
  ,("le above literal-left", accepted (document "leChar#" [lit "65", var first])
      -- 65 <= 66 is True: source order compares the literal left operand
      -- against the input, so the tight above-edge admits.
      (\plan -> runPlan plan 66 == Right (1, 91)))
  ,("gt ASCII above NUL literal", accepted (document "gtChar#" [var first, lit "0"])
      (\plan -> runPlan plan 65 == Right (1, 91)))
  ,("gt reflexive refuses", accepted (document "gtChar#" [var first, lit "65"])
      (\plan -> runPlan plan 65 == Right (0, 91)))
  ,("gt below literal-left refuses", accepted (document "gtChar#" [lit "1114111", var first])
      (\plan -> runPlan plan 1114111 == Right (0, 91)))
  ,("ge max scalar reflexive", accepted (document "geChar#" [var first, lit "1114111"])
      (\plan -> runPlan plan 1114111 == Right (1, 91)))
  ,("ge below literal refuses", accepted (document "geChar#" [var first, lit "65"])
      (\plan -> runPlan plan 64 == Right (0, 91)))
  ,("ge NUL literal-left reflexive", accepted (document "geChar#" [lit "0", var first])
      (\plan -> runPlan plan 0 == Right (1, 91)))]

-- The unary predicate uses the ORIGINAL v1 vocabulary. Later gates also
-- retain those old ops; an unknown gate may parse old ops structurally but
-- fails typed use.
gateChecks :: [(String, Bool)]
gateChecks = concat
  [case project (document name [var first, lit "65"]) of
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

-- The sibling two-var CharPredicate lane keeps its original shape, and the
-- literal lane stays disjoint from it in BOTH directions: two-var
-- documents refuse here but admit there, while formal-plus-literal
-- documents admit here but refuse there. No double-admit.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks =
  [("two-var char predicate retained " ++ name, refused (project doc)
      && case projectCharPredicatePlan wanted method docHash sourceHash doc of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
  | name <- ["eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"]
  , let doc = alter rhsPath (put "args" (JArr [arg first, arg second]))
          (document name [var first, var second])]
  ++ [("literal document not admitted by two-var lane " ++ name ++ " left " ++ show leftLiteral,
        accepted doc roundTrip
        && refused (projectCharPredicatePlan wanted method docHash sourceHash doc))
     | name <- ["eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"], leftLiteral <- [False, True]
     , let doc = document name (if leftLiteral then [lit "65", var first] else [var first, lit "65"])]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ boundaryChecks ++ gateChecks ++ crossLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("CharPredicateLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
