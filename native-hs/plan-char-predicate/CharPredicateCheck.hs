-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused tests of the actual Char# projector, using the pinned captured
-- binder/closure/op/operand vocabulary. The synthetic documents omit the
-- outer schema/header prerequisite on purpose; they are not frontend exports
-- or a native semantic oracle. fixtures/char/Main.hs supplies the later real
-- pinned-GHC/native/JAR differential; fresh capture remains UNRUN.
--
-- Build with pinned GHC, -Wall -Werror -hide-all-packages -package base and
-- -i paths for plan-char-predicate, plan-word-order, plan-int-predicate,
-- plan-model, jstg-reader, jstg-lowerer and worker-encoder. Run the resulting
-- check under the existing bounded sandbox.
module Main (main) where

import CharPredicate (projectCharPredicatePlan)
import Data.Int (Int64)
import Data.List (isInfixOf)
import IntPredicate (projectPredicatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordOrder (projectWordOrderPlan)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawLtC" "v"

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
  ("name", JStr "rawLtC"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first, arg second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "ltChar#" [var first, var second]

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
project = projectCharPredicatePlan wanted method docHash sourceHash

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
-- 0/1 bank inputs, cat-2 local intervals, result bank0 and explicit RETURN.
expectedCode :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
expectedCode loads branch taken fall =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4 ]
  ++ loads
  ++ [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
     , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
     , OLdcLong taken, OLStore 6, OLabel "predicate_join" [0, 1, 2, 4, 6] ]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

biasedSlot :: Int -> [Op]
biasedSlot slot = [OLLoad slot, OLdcLong (-9223372036854775808), OLAdd]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("physical " ++ name, accepted (document name [var first, var second])
      (\plan -> pCode plan == expectedCode loads branch taken fall
        && length (pCode plan) == expectedLen && roundTrip plan))
  | (name, loads, branch, taken, fall, expectedLen) <-
      [("ltChar#", biasedSlot 2 ++ biasedSlot 4, OIflt, 1, 0, 33)
      ,("leChar#", biasedSlot 4 ++ biasedSlot 2, OIflt, 0, 1, 33)
      ,("gtChar#", biasedSlot 4 ++ biasedSlot 2, OIflt, 1, 0, 33)
      ,("geChar#", biasedSlot 2 ++ biasedSlot 4, OIflt, 0, 1, 33)
      ,("eqChar#", [OLLoad 2, OLLoad 4], OIfeq, 1, 0, 29)
      ,("neChar#", [OLLoad 2, OLLoad 4], OIfeq, 0, 1, 29)] ]
  ++ [("source operand order", accepted (document "ltChar#" [var second, var first])
          (\plan -> pCode plan == expectedCode (biasedSlot 4 ++ biasedSlot 2) OIflt 1 0))
     ,("same formal twice", accepted (document "eqChar#" [var first, var first])
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 2] OIfeq 1 0))
     ,("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawLtC" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("binds", JArr [entry "ltChar#" [var first, var second]])]])]) roundTrip)
     ,("same short name distinct ordinals", accepted sameName roundTrip)
     ,("key order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("largest formal ordinal", accepted (alter (formalPath ++ [Key "id"])
          (put "ord" (JNum "2147483647"))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum "2147483647")) base)) roundTrip)
     ,("global ordinal preserved at selection", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)]
  where
    sameName = alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "x" "1"))
      (alter (bodyPath ++ [Key "args", Index 1, Key "var"]) (const (local "x" "1")) base)

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "ltChar#" [var first, var second], entry "gtChar#" [var first, var second]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "ltChar#" [var first, var second])]])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("unknown identity field", alter (operandPath ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
  , ("duplicate formal identities", alter (rhsPath ++ [Key "args", Index 1]) (const (arg first)) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("formal ordinal string", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) base)
  , ("operand ordinal missing", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("fully qualified operand decoy", alter (operandPath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("operand has extra field", alter operandPath (put "extra" (JBool True)) base)
  , ("empty operand", alter operandPath (const (JObj [])) base)
  , ("missing operation", alter bodyPath (dropKey "op") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "plusWord#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, var first])) base)
  , ("one formal", alter rhsPath (put "args" (JArr [arg first])) base)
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
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "word", JStr "word"])) base)
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["ltWord#", "leWord#", "gtWord#", "geWord#", "eqWord#", "neWord#",
          "<#", "<=#", ">#", ">=#", "==#", "/=#", "plusWord#", "ord#", "chr#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("char literal refuses", document "ltChar#" [var first,
        JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "word"), ("value", JStr "65")])]])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [ ("bank mapping " ++ show (x, y), refused
      (projectCharPredicatePlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)] ]
  ++ [("bad doc hash " ++ show hash, refused
        (projectCharPredicatePlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectCharPredicatePlan wanted method docHash "not-a-hash" base))
     ,("bad method name", refused (projectCharPredicatePlan wanted (method {msName = "bnotdigits"}) docHash sourceHash base))
     ,("bad owner shape", refused (projectCharPredicatePlan wanted (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("unknown namespace", refused (projectCharPredicatePlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectCharPredicatePlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan
        {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
    , ("slot limit refuses", refused (validatePlan (plan
        {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , ("category-two split refuses", refused (validatePlan (plan
        {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]})))
    , ("upper-half local load refuses", refused (validatePlan (plan
        {pCode = map (\operation -> if operation == OLLoad 2 then OLLoad 3 else operation) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan
        {pCode = filter (/= OLStore 6) (pCode plan)})))
    , ("instruction limit refuses", refused (validatePlan (plan
        {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    , ("taken label cannot claim uninitialized result", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OLabel "predicate_taken" _ -> OLabel "predicate_taken" [0, 1, 2, 4, 6]
          _ -> operation) (pCode plan)})))
    , ("join label must retain result initialization", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OLabel "predicate_join" _ -> OLabel "predicate_join" [0, 1, 2, 4]
          _ -> operation) (pCode plan)})))
    , ("missing target refuses", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OIflt _ -> OIflt "missing"
          _ -> operation) (pCode plan)})))
    , ("backward branch refuses", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OGoto _ -> OGoto "entry"
          _ -> operation) (pCode plan)})))
    , ("LCmp stack type is required", refused (validatePlan (plan
        {pCode = filter (/= OLCmp) (pCode plan)})))
    ]

-- Physical execution uses signed Int64 addition/LCmp and word-bank bit
-- transfers; the independent oracles below use unsigned Integer code points.
-- Only forward targets in the remaining suffix are interpreted, so the
-- small model terminates without trusting a mutable program counter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int -> Int -> Either String (Int, Int)
runPlan plan x y = go (pCode plan) [] [] (x, y)
  where
    targetCode :: String -> [Op] -> Either String [Op]
    targetCode label ops = case dropWhile (not . matches) ops of
      [] -> Left "missing forward label"
      suffix -> Right suffix
      where
        matches (OLabel name _) = name == label
        matches _ = False
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int, Int)
       -> Either String (Int, Int)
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

-- NUL, ASCII, Latin-1, BMP and supplementary edges plus max Unicode.
edgeValues :: [Int]
edgeValues = [0, 1, 65, 0x7F, 0x80, 0xFF, 0x100, 0x7FF, 0x800, 0xFFFF, 0x10000, 0x10FFFF]

modelChecks :: [(String, Bool)]
modelChecks =
  [(name ++ " operands " ++ show (i, j) ++ " input " ++ show (x, y),
      let a = inputAt i x y; b = inputAt j x y; truth = charCompare a b
      in truth == integerCompare (toInteger a) (toInteger b)
        && accepted (document name [var (identAt i), var (identAt j)])
          (\plan -> runPlan plan x y == Right (if truth then 1 else 0, y)))
  | (name, charCompare, integerCompare) <- comparisons
  , i <- [0, 1], j <- [0, 1], x <- edgeValues, y <- edgeValues]
  where
    comparisons :: [(String, Int -> Int -> Bool, Integer -> Integer -> Bool)]
    comparisons = [("ltChar#", (<), (<)), ("leChar#", (<=), (<=)),
      ("gtChar#", (>), (>)), ("geChar#", (>=), (>=)),
      ("eqChar#", (==), (==)), ("neChar#", (/=), (/=))]
    identAt :: Int -> JVal
    identAt 0 = first
    identAt _ = second
    inputAt :: Int -> Int -> Int -> Int
    inputAt 0 x _ = x
    inputAt _ _ y = y

boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [("max Unicode above supplementary", accepted base (\plan ->
      runPlan plan 0x10FFFF 0x10000 == Right (0, 0x10000)))
  ,("NUL below everything", accepted base (\plan ->
      runPlan plan 0 1 == Right (1, 1)))
  ,("eq at max Unicode", accepted (document "eqChar#" [var first, var second]) (\plan ->
      runPlan plan 0x10FFFF 0x10FFFF == Right (1, 0x10FFFF)))
  ,("ne across ASCII boundary", accepted (document "neChar#" [var first, var second]) (\plan ->
      runPlan plan 0x7F 0x80 == Right (1, 0x80)))
  ,("ge reflexive on surrogate edge", accepted (document "geChar#" [var first, var second]) (\plan ->
      runPlan plan 0xD800 0xD800 == Right (1, 0xD800)))
  ,("le BMP against supplementary", accepted (document "leChar#" [var first, var second]) (\plan ->
      runPlan plan 0xFFFF 0x10000 == Right (1, 0x10000)))
  ,("gt supplementary against BMP", accepted (document "gtChar#" [var first, var second]) (\plan ->
      runPlan plan 0x10000 0xFFFF == Right (1, 0xFFFF)))]

-- Sibling lanes refuse Char# documents: signed Int# predicates need [int]
-- formals and Word# order needs a different operator family, and this
-- projector refuses their operators in turn.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks =
  [("char order distinct from Word# order " ++ name, accepted doc roundTrip
      && refused (projectWordOrderPlan wanted method docHash sourceHash doc))
  | name <- ["ltChar#", "leChar#", "gtChar#", "geChar#", "eqChar#", "neChar#"]
  , let doc = document name [var first, var second]]
  ++ [("char order distinct from signed Int# predicates " ++ name, accepted doc roundTrip
      && refused (projectPredicatePlan wanted method docHash sourceHash doc))
  | name <- ["ltChar#", "leChar#", "gtChar#", "geChar#", "eqChar#", "neChar#"]
  , let doc = document name [var first, var second]]
  ++ [("Word# order stays separate " ++ name, refused (project doc)
        && case projectWordOrderPlan wanted method docHash sourceHash doc of
          Left _ -> False
          Right plan -> validatePlan plan == Right ())
     | name <- ["ltWord#", "leWord#", "gtWord#", "geWord#"]
     , let doc = document name [var first, var second]]
  ++ [("signed Int# predicates stay separate " ++ name, refused (project doc)
        && case projectPredicatePlan wanted method docHash sourceHash intDoc of
          Left _ -> False
          Right plan -> validatePlan plan == Right ())
     | name <- ["<#", "<=#", ">#", ">=#", "==#", "/=#"]
     , let intDoc = alter (rhsPath ++ [Key "args", Index 0]) (put "reps" (JArr [JStr "int"]))
             (alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr "int"]))
               (document name [var first, var second]))]
  ++ [("sized word predicates stay separate " ++ name, refused (project doc))
     | name <- ["ltWord8#", "leWord8#", "gtWord8#", "geWord8#", "eqWord8#", "neWord8#"]
     , let doc = alter (rhsPath ++ [Key "args", Index 0]) (put "reps" (JArr [JStr "word8"]))
             (alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr "word8"]))
               (document name [var first, var second]))]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ boundaryChecks ++ crossLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("CharPredicateCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
