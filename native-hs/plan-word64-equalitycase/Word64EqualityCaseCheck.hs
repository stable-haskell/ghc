-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure projection checks. Synthetic documents test admission only;
-- they are NOT frontend captures or native/JAR qualification. The independent
-- unsigned model (Word64 cross-checked against Integer) checks equality
-- direction, operand order, arm placement, and wrap. Equality needs no bias.
-- The real fixture has no golden: a fresh pinned native run must supply it.
--
-- Build with pinned GHC, -Wall -Werror -hide-all-packages -package base and
-- -i paths for plan-word64-equalitycase, plan-model, jstg-reader, jstg-lowerer
-- and worker-encoder. Run the resulting check under the existing bounded
-- sandbox.
module Main (main) where

import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Word (Word64)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Word64EqualityCase (projectWord64EqualityCasePlan)

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

wantedFor :: String -> WantedWorker
wantedFor name = WantedWorker "main" "Main" name "v"

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

globalFor :: String -> JVal
globalFor name = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr name), ("ns", JStr "v"), ("unit", JStr "main")]

first, second, binderId :: JVal
first = local "x" "0"
second = local "y" "0"
binderId = local "c" "0"

var :: JVal -> JVal
var ident = JObj [("var", ident)]

wlit :: String -> JVal
wlit digits = JObj [("lit", JObj [("l", JStr "number"),
  ("type", JStr "word64"), ("value", JStr digits)])]

formal :: JVal -> JVal
formal ident = JObj [("id", ident), ("reps", JArr [JStr "word64"])]

scrut :: String -> JVal -> JVal -> JVal
scrut name left right = JObj [("e", JStr "op"), ("op", JObj
  [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr [left, right]),
  ("result_reps", JArr [JStr "int"])]

arm :: String -> JVal -> JVal -> JVal
arm name left right = JObj [("e", JStr "op"), ("op", JObj
  [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr [left, right]),
  ("result_reps", JArr [JStr "word64"])]

alt :: Bool -> JVal -> JVal
alt truth armBody = JObj [("con", if truth then JObj
  [("c", JStr "lit"), ("lit", JObj [("l", JStr "number"),
    ("type", JStr "int"), ("value", JStr "1")])]
  else JObj [("c", JStr "default")]), ("binders", JArr []), ("rhs", armBody)]

entryFor :: String -> String -> JVal -> JVal -> JVal
entryFor workerName cmpOp thenArm elseArm = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalFor workerName),
    ("reps", JArr [JStr "lifted"])]),
   ("rhs", JObj [("args", JArr [formal first, formal second]), ("body", JObj
      [("e", JStr "case"), ("scrut", scrut cmpOp (var first) (var second)),
       ("binder", JObj [("id", binderId), ("reps", JArr [JStr "int"])]),
       ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "int")]),
       ("alts", JArr [alt True thenArm, alt False elseArm])]),
    ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
    ("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]

documentFor :: String -> String -> JVal -> JVal -> JVal
documentFor workerName cmpOp thenArm elseArm =
  JObj [("bindings", JArr [entryFor workerName cmpOp thenArm elseArm])]

plusArm, minusArm, timesArm :: JVal
plusArm = arm "plusWord64#" (var first) (var second)
minusArm = arm "subWord64#" (var first) (var second)
timesArm = arm "timesWord64#" (var first) (var second)

base :: JVal
base = documentFor "rawEqCaseW64" "eqWord64#" plusArm minusArm

projectFor :: String -> JVal -> Either String Plan
projectFor name = projectWord64EqualityCasePlan (wantedFor name) method docHash sourceHash

project :: JVal -> Either String Plan
project = projectFor "rawEqCaseW64"

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused _ = False

roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted = acceptedFor "rawEqCaseW64"

acceptedFor :: String -> JVal -> (Plan -> Bool) -> Bool
acceptedFor name doc predicate = case projectFor name doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && roundTrip plan && predicate plan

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

bindingPath, rhsPath, bodyPath, scrutPath, binderPath, altsPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
scrutPath = bodyPath ++ [Key "scrut"]
binderPath = bodyPath ++ [Key "binder"]
altsPath = bodyPath ++ [Key "alts"]

-- Independently restated emission: bank reads, direct condition loads in
-- lcmp order (equality needs no bias), single ifeq spine, fall-through
-- else arm, taken then arm, word-bank writeback and the explicit Abi
-- RETURN 2 tail.
bankReads :: [Op]
bankReads =
  [ OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4 ]

plusOps, minusOps, timesOps :: [Op]
plusOps = [OLLoad 2, OLLoad 4, OLAdd, OLStore 6]
minusOps = [OLLoad 2, OLLoad 4, OLSub, OLStore 6]
timesOps = [OLLoad 2, OLLoad 4, OLMul, OLStore 6]

tailCode :: [Op]
tailCode = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

expected :: Int -> Int -> [Op] -> [Op] -> [Op]
expected condFirst condSecond thenOps elseOps =
  [OLabel "entry" [0, 1]] ++ bankReads
  ++ [OLLoad condFirst, OLLoad condSecond]
  ++ [OLCmp, OIfeq "l_then"] ++ elseOps
  ++ [OGoto "l_join", OLabel "l_then" [0, 1, 2, 4]] ++ thenOps
  ++ [OLabel "l_join" [0, 1, 2, 4, 6]] ++ tailCode

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("physical eqWord64#", accepted base (\plan ->
      pCode plan == expected 2 4 plusOps minusOps && length (pCode plan) == 33))
  , ("physical neWord64# swaps arms", acceptedFor "rawNeCaseW64"
      (documentFor "rawNeCaseW64" "neWord64#" plusArm minusArm) (\plan ->
        pCode plan == expected 2 4 minusOps plusOps && length (pCode plan) == 33))
  , ("arm direction swapped eq", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" minusArm timesArm) (\plan ->
        pCode plan == expected 2 4 minusOps timesOps))
  , ("arm direction swapped ne", acceptedFor "rawNeCaseW64"
      (documentFor "rawNeCaseW64" "neWord64#" timesArm plusArm) (\plan ->
        pCode plan == expected 2 4 plusOps timesArm))
  , ("alternative order", accepted
      (alter altsPath reverseArray base) (\plan -> case project base of
        Right other -> pCode plan == pCode other
        Left _ -> False))
  , ("swapped scrutinee formals", accepted
      (alter (scrutPath ++ [Key "args"]) reverseArray base) (\plan ->
        pCode plan == expected 4 2 plusOps minusOps))
  , ("same formal twice", accepted
      (alter (scrutPath ++ [Key "args", Index 1]) (const (var first)) base) (\plan ->
        pCode plan == expected 2 2 plusOps minusOps))
  , ("word64 literal arm endpoints", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" (arm "plusWord64#" (var first) (wlit "18446744073709551615"))
        (arm "subWord64#" (var first) (wlit "9223372036854775808"))) (\plan ->
        pCode plan == expected 2 4
          [OLLoad 2, OLdcLong (-1), OLAdd, OLStore 6]
          [OLLoad 2, OLdcLong (-9223372036854775808), OLSub, OLStore 6]))
  , ("slots admission and bindings", accepted base (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
      && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
      && pWorker plan == WorkerIdent "main" "Main" "rawEqCaseW64" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7"
      && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("bind group", accepted (JObj [("bindings", JArr
      [JObj [("kind", JStr "bind"), ("binds", JArr [entryFor "rawEqCaseW64" "eqWord64#" plusArm minusArm])]])]) roundTrip)
  , ("same short name distinct ordinals", accepted sameName roundTrip)
  , ("key order irrelevant", accepted (reverseObjects base) roundTrip)
  , ("case diagnostic names the construct", case project
      (alter bodyPath (put "e" (JStr "op")) base) of
      Left why -> "not an equality case" `isInfixOf` why
      Right _ -> False)
  ]
  where
    sameName = alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "x" "1"))
      (alter (scrutPath ++ [Key "args", Index 1, Key "var"]) (const (local "x" "1"))
      (alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1, Key "var"]) (const (local "x" "1"))
      (alter (altsPath ++ [Index 1, Key "rhs", Key "args", Index 1, Key "var"]) (const (local "x" "1")) base)))
    reverseArray (JArr values) = JArr (reverse values)
    reverseArray _ = error "expected array"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("direct op body", alter bodyPath (const
      (scrut "eqWord64#" (var first) (var second))) base)
  , ("signed comparison body", alter bodyPath (const (JObj
      [("e", JStr "case"), ("scrut", scrut "==#" (var first) (var second)),
       ("binder", JObj [("id", binderId), ("reps", JArr [JStr "int"])]),
       ("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "int")]),
       ("alts", JArr [alt True plusArm, alt False minusArm])])) base)
  , ("word-order comparison body", alter (scrutPath ++ [Key "op", Key "name"])
      (const (JStr "eqWord#")) base)
  , ("capture", alter (rhsPath ++ [Key "free"]) (const (JArr [first])) base)
  , ("thunk", alter (rhsPath ++ [Key "update"]) (const (JStr "updatable")) base)
  , ("rhs constructor", alter (rhsPath ++ [Key "kind"]) (const (JStr "con")) base)
  , ("one formal", alter (rhsPath ++ [Key "args"]) (const (JArr [formal first])) base)
  , ("three formals", alter (rhsPath ++ [Key "args"])
      (const (JArr [formal first, formal second, formal binderId])) base)
  , ("duplicate formals", alter (rhsPath ++ [Key "args", Index 1]) (const (formal first)) base)
  , ("word formal", alter (rhsPath ++ [Key "args", Index 0, Key "reps"])
      (const (JArr [JStr "word"])) base)
  , ("int formal", alter (rhsPath ++ [Key "args", Index 0, Key "reps"])
      (const (JArr [JStr "int"])) base)
  , ("int result", alter (rhsPath ++ [Key "type_reps"]) (const (JArr [JStr "int"])) base)
  , ("word result", alter (rhsPath ++ [Key "type_reps"]) (const (JArr [JStr "word"])) base)
  , ("wrong top rep", alter (bindingPath ++ [Key "binder", Key "reps"])
      (const (JArr [JStr "word64"])) base)
  , ("word64 scrutinee result", alter (scrutPath ++ [Key "result_reps"])
      (const (JArr [JStr "word64"])) base)
  , ("word scrutinee result", alter (scrutPath ++ [Key "result_reps"])
      (const (JArr [JStr "word"])) base)
  , ("word64 case binder", alter binderPath (const (JObj
      [("id", binderId), ("reps", JArr [JStr "word64"])])) base)
  , ("word case binder", alter binderPath (const (JObj
      [("id", binderId), ("reps", JArr [JStr "word"])])) base)
  , ("case binder duplicates formal", alter (binderPath ++ [Key "id"]) (const first) base)
  , ("case binder as scrutinee operand", alter (scrutPath ++ [Key "args", Index 0])
      (const (var binderId)) base)
  , ("int case binder as word64 arm operand", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 0])
      (const (var binderId)) base)
  , ("out of scope arm variable", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 0])
      (const (var (local "absent" "0"))) base)
  , ("ordinal decoy", alter (scrutPath ++ [Key "args", Index 0, Key "var", Key "ord"])
      (const (JNum "1")) base)
  , ("missing ordinal", alter (scrutPath ++ [Key "args", Index 0, Key "var"]) (dropKey "ord") base)
  , ("bad ordinal", alter (scrutPath ++ [Key "args", Index 0, Key "var", Key "ord"])
      (const (JNum "2147483648")) base)
  , ("qualified operand", alter (scrutPath ++ [Key "args", Index 0, Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("unknown identity field", alter (scrutPath ++ [Key "args", Index 0, Key "var"])
      (put "parent" (JStr "decoy")) base)
  , ("duplicate identity field", alter (scrutPath ++ [Key "args", Index 0, Key "var"])
      (duplicate "name" (JStr "x")) base)
  , ("extra operand key", alter (scrutPath ++ [Key "args", Index 0]) (put "extra" JNull) base)
  , ("one scrutinee argument", alter (scrutPath ++ [Key "args"])
      (const (JArr [var first])) base)
  , ("three scrutinee arguments", alter (scrutPath ++ [Key "args"])
      (const (JArr [var first, var second, var first])) base)
  , ("scrutinee word64 literal", alter (scrutPath ++ [Key "args", Index 0])
      (const (wlit "1")) base)
  , ("foreign scrutinee", alter (scrutPath ++ [Key "op", Key "k"]) (const (JStr "foreign")) base)
  , ("zero truth tag", alter (altsPath ++ [Index 0, Key "con", Key "lit", Key "value"])
      (const (JStr "0")) base)
  , ("word64 truth tag", alter (altsPath ++ [Index 0, Key "con", Key "lit", Key "type"])
      (const (JStr "word64")) base)
  , ("three alternatives", alter altsPath
      (const (JArr [alt True plusArm, alt True minusArm, alt False plusArm])) base)
  , ("missing default", alter altsPath (const (JArr [alt True plusArm])) base)
  , ("missing truth arm", alter altsPath (const (JArr [alt False minusArm])) base)
  , ("duplicate truth arm", alter altsPath
      (const (JArr [alt True plusArm, alt True minusArm])) base)
  , ("alt binds variables", alter (altsPath ++ [Index 0, Key "binders"])
      (const (JArr [formal binderId])) base)
  , ("algebraic case", alter (bodyPath ++ [Key "alt_type", Key "t"]) (const (JStr "alg")) base)
  , ("word64 case rep", alter (bodyPath ++ [Key "alt_type", Key "rep"]) (const (JStr "word64")) base)
  , ("call arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "app"), ("fun", first), ("args", JArr [var first])])) base)
  , ("bare variable arm", alter (altsPath ++ [Index 0, Key "rhs"]) (const (var first)) base)
  , ("bare literal arm", alter (altsPath ++ [Index 0, Key "rhs"]) (const (wlit "1")) base)
  , ("nested case arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "case")])) base)
  , ("let arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "let")])) base)
  , ("tick arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "tick")])) base)
  , ("unsupported arm op", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (arm "and#" (var first) (var second))) base)
  , ("word arm op", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (arm "plusWord#" (var first) (var second))) base)
  , ("int arm result", alter (altsPath ++ [Index 0, Key "rhs", Key "result_reps"])
      (const (JArr [JStr "int"])) base)
  , ("one arm argument", alter (altsPath ++ [Index 0, Key "rhs", Key "args"])
      (const (JArr [var first])) base)
  , ("three arm arguments", alter (altsPath ++ [Index 0, Key "rhs", Key "args"])
      (const (JArr [var first, var second, var first])) base)
  , ("arm literal out of word64 range", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (wlit "18446744073709551616")) base)
  , ("negative arm literal", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (wlit "-1")) base)
  , ("noncanonical arm literal", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (wlit "01")) base)
  , ("word-typed arm literal", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (JObj [("lit", JObj [("l", JStr "number"),
        ("type", JStr "word"), ("value", JStr "1")])])) base)
  , ("ambiguous worker", alter [Key "bindings"]
      (const (JArr [entryFor "rawEqCaseW64" "eqWord64#" plusArm minusArm,
                    entryFor "rawEqCaseW64" "eqWord64#" minusArm plusArm])) base)
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("no top-level binding", JObj [("bindings", JArr [])])
  ]

refusalChecks :: [(String, Bool)]
refusalChecks = [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
  ++ [("non-comparison scrutinee " ++ name, refused (project
        (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr name)) base)))
      | name <- ["plusWord64#", "subWord64#", "timesWord64#", "plusWord#", "and#"]]
  ++ [("arithmetic scrutinee refused " ++ name, refused (project
        (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr name)) base)))
      | name <- ["plusWord64#", "subWord64#", "timesWord64#"]]
  ++ [("ordered comparison is not equality " ++ name, refused (project
        (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr name)) base)))
      | name <- ["ltWord64#", "leWord64#", "gtWord64#", "geWord64#",
                 "ltWord#", "eqWord#", "neWord#"]]
  ++ [("bank mapping " ++ show (x, y), refused
      (projectWord64EqualityCasePlan (wantedFor "rawEqCaseW64") (method {msBankX = x, msBankY = y}) docHash sourceHash base))
      | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2, 1), (2147483648, 1)]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectWord64EqualityCasePlan (wantedFor "rawEqCaseW64") method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused
        (projectWord64EqualityCasePlan (wantedFor "rawEqCaseW64") method docHash "not-a-hash" base))
     ,("bad method name", refused
        (projectWord64EqualityCasePlan (wantedFor "rawEqCaseW64") (method {msName = "bwrong"}) docHash sourceHash base))
     ,("bare method name", refused
        (projectWord64EqualityCasePlan (wantedFor "rawEqCaseW64") (method {msName = "b"}) docHash sourceHash base))
     ,("bad owner shape", refused
        (projectWord64EqualityCasePlan (wantedFor "rawEqCaseW64") (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("unknown namespace", refused
        (projectWord64EqualityCasePlan (WantedWorker "main" "Main" "rawEqCaseW64" "c") method docHash sourceHash base))
     ,("empty wanted identity", refused
        (projectWord64EqualityCasePlan (wantedFor "") method docHash sourceHash base))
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
          OLabel "l_then" _ -> OLabel "l_then" [0, 1, 2, 4, 6]
          _ -> operation) (pCode plan)})))
    , ("join label must retain result initialization", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OLabel "l_join" _ -> OLabel "l_join" [0, 1, 2, 4]
          _ -> operation) (pCode plan)})))
    , ("missing target refuses", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OIfeq _ -> OIfeq "missing"
          _ -> operation) (pCode plan)})))
    , ("backward branch refuses", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OGoto _ -> OGoto "entry"
          _ -> operation) (pCode plan)})))
    , ("LCmp stack type is required", refused (validatePlan (plan
        {pCode = filter (/= OLCmp) (pCode plan)})))
    ]

-- Physical execution uses signed Int64 addition/subtraction/multiplication,
-- LCmp, and word-bank bit transfers; the independent oracles below use
-- unsigned Word64 cross-checked against Integer. Only forward targets in
-- the remaining suffix are interpreted, so the small model terminates
-- without trusting a mutable program counter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Word64 -> Word64 -> Either String (Word64, Word64)
runPlan plan x y = go (pCode plan) [] [] (x, y)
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
    go (OLAdd : ops) (Wide r : Wide l : stack) locals bank =
      go ops (Wide (l + r) : stack) locals bank
    go (OLSub : ops) (Wide r : Wide l : stack) locals bank =
      go ops (Wide (l - r) : stack) locals bank
    go (OLMul : ops) (Wide r : Wide l : stack) locals bank =
      go ops (Wide (l * r) : stack) locals bank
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

edgeValues :: [Word64]
edgeValues = [0, 1, 2, 7, 9223372036854775807, 9223372036854775808, maxBound - 1, maxBound]

-- Unsigned equality modeled independently with Integer: the admitted
-- plan must execute the matching arm.
cmpModel :: String -> Word64 -> Word64 -> Bool
cmpModel name x y = case name of
  "eqWord64#" -> xi == yi
  "neWord64#" -> xi /= yi
  _ -> error "unknown comparison"
  where
    xi = toInteger x
    yi = toInteger y

armModel :: String -> Word64 -> Word64 -> Word64
armModel name x y = case name of
  "plusWord64#" -> wrap (xi + yi)
  "subWord64#" -> wrap (xi - yi)
  "timesWord64#" -> wrap (xi * yi)
  _ -> error "unknown arm"
  where
    xi = toInteger x
    yi = toInteger y
    wrap wide = fromInteger (wide `mod` 18446744073709551616)

-- The branch decision always reads the scrutinee inputs (x, y); only the
-- arm leaves read the selected operands (a, b).
sourceResult :: String -> String -> String -> Word64 -> Word64 -> Word64 -> Word64 -> Word64
sourceResult cmpOp thenOp elseOp x y a b =
  armModel (if cmpModel cmpOp x y then thenOp else elseOp) a b

modelPairs :: [(Word64, Word64)]
modelPairs = [(7, 2), (2, 7), (7, 7), (0, 0), (0, 1), (1, 0),
  (0, maxBound), (maxBound, 0), (maxBound, maxBound), (5, 5)]

modelChecks :: [(String, Bool)]
modelChecks =
  [("unsigned model " ++ cmpOp ++ "/" ++ thenOp ++ "/" ++ elseOp
    ++ " operands " ++ show (i, j) ++ " input " ++ show (x, y),
    let a = inputAt i x y
        b = inputAt j x y
    in accepted (documentFor "rawEqCaseW64" cmpOp
          (arm thenOp (var (identAt i)) (var (identAt j)))
          (arm elseOp (var (identAt i)) (var (identAt j))))
        (\plan -> runPlan plan x y == Right (sourceResult cmpOp thenOp elseOp x y a b, y)))
  | cmpOp <- ["eqWord64#", "neWord64#"]
  , (thenOp, elseOp) <- [("plusWord64#", "subWord64#"), ("subWord64#", "timesWord64#"),
      ("timesWord64#", "plusWord64#")]
  , i <- [0, 1], j <- [0, 1], (x, y) <- modelPairs]
  where
    identAt :: Int -> JVal
    identAt 0 = first
    identAt _ = second
    inputAt :: Int -> Word64 -> Word64 -> Word64
    inputAt 0 x _ = x
    inputAt _ _ y = y

-- The native Word64 operators must coincide with the Integer model on
-- every edge pair; modelChecks then test the plan against one of them.
agreeChecks :: [(String, Bool)]
agreeChecks =
  [("agree " ++ cmpOp ++ " " ++ show (x, y), wordCmp cmpOp x y == cmpModel cmpOp x y)
  | cmpOp <- ["eqWord64#", "neWord64#"], x <- edgeValues, y <- edgeValues]
  ++ [("agree " ++ armOp ++ " " ++ show (x, y), wordArm armOp x y == armModel armOp x y)
  | armOp <- ["plusWord64#", "subWord64#", "timesWord64#"], x <- edgeValues, y <- edgeValues]
  where
    wordCmp :: String -> Word64 -> Word64 -> Bool
    wordCmp name x y = case name of
      "eqWord64#" -> x == y
      "neWord64#" -> x /= y
      _ -> error "unknown comparison"
    wordArm :: String -> Word64 -> Word64 -> Word64
    wordArm name x y = case name of
      "plusWord64#" -> x + y
      "subWord64#" -> x - y
      "timesWord64#" -> x * y
      _ -> error "unknown arm"

wrapChecks :: [(String, Bool)]
wrapChecks =
  [ ("minus wraps below zero", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" (arm "subWord64#" (var first) (var second)) minusArm)
      (\plan -> runPlan plan 0 1 == Right (maxBound, 1)))
  , ("plus wraps above maxBound", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" (arm "plusWord64#" (var first) (var second)) minusArm)
      (\plan -> runPlan plan (maxBound - 1) maxBound == Right (maxBound - 2, maxBound)))
  , ("times high-bit wrap", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" (arm "timesWord64#" (var first) (wlit "2")) minusArm)
      (\plan -> runPlan plan 9223372036854775808 maxBound == Right (0, maxBound)))
  , ("boundary equality takes then for eq", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" plusArm minusArm)
      (\plan -> runPlan plan 5 5 == Right (10, 5)))
  , ("boundary equality takes else for ne", acceptedFor "rawNeCaseW64"
      (documentFor "rawNeCaseW64" "neWord64#" plusArm minusArm)
      (\plan -> runPlan plan 5 5 == Right (0, 5)))
  , ("boundary inequality takes else for eq", accepted
      (documentFor "rawEqCaseW64" "eqWord64#" plusArm minusArm)
      (\plan -> runPlan plan 5 6 == Right (maxBound, 6)))
  , ("boundary inequality takes then for ne", acceptedFor "rawNeCaseW64"
      (documentFor "rawNeCaseW64" "neWord64#" plusArm minusArm)
      (\plan -> runPlan plan 5 6 == Right (11, 6)))
  ]

crossChecks :: [(String, Bool)]
crossChecks =
  [ ("direct unsigned body stays separate", refused
      (projectWord64EqualityCasePlan (wantedFor "rawDirectW64") method docHash sourceHash directDoc))
  , ("signed equality scrutinee stays separate", refused (project
      (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr "==#")) base)))
  , ("word64 order scrutinee stays separate", refused (project
      (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr "ltWord64#")) base)))
  ]
  where
    directDoc = JObj [("bindings", JArr [JObj
      [("binder", JObj [("exported", JBool True), ("id", globalFor "rawDirectW64"),
        ("reps", JArr [JStr "lifted"])]),
       ("rhs", JObj [("args", JArr [formal first, formal second]), ("body", JObj
          [("args", JArr [var first, var second]), ("e", JStr "op")
          ,("op", JObj [("k", JStr "primop"), ("name", JStr "eqWord64#")])
          ,("result_reps", JArr [JStr "int"])])
        ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
        ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]])]

main :: IO ()
main = do
  let checks = positiveChecks ++ refusalChecks ++ layoutChecks
        ++ modelChecks ++ agreeChecks ++ wrapChecks ++ crossChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word64EqualityCaseCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
