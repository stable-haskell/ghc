-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure projection checks. Synthetic documents test admission only;
-- they are NOT frontend captures or native/JAR qualification. The independent
-- equality model (Int64 cross-checked against Integer) checks primop
-- direction, arm placement, wrap, and edges (minBound/maxBound/equal pairs).
-- The real fixture has no golden: a fresh pinned native run must supply it.
--
-- Build with pinned GHC, -Wall -Werror -hide-all-packages -package base and
-- -i paths for plan-int64-equalitycase, plan-model, jstg-reader, jstg-lowerer
-- and worker-encoder. Run the resulting check under the existing bounded
-- sandbox.
module Main (main) where

import Data.Int (Int64)
import Data.List (isInfixOf)
import Int64EqualityCase (projectInt64EqualityCasePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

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

ilit :: String -> JVal
ilit digits = JObj [("lit", JObj [("l", JStr "number"),
  ("type", JStr "int64"), ("value", JStr digits)])]

formal :: JVal -> JVal
formal ident = JObj [("id", ident), ("reps", JArr [JStr "int64"])]

scrut :: String -> JVal -> JVal -> JVal
scrut name left right = JObj [("e", JStr "op"), ("op", JObj
  [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr [left, right]),
  ("result_reps", JArr [JStr "int"])]

arm :: String -> JVal -> JVal -> JVal
arm name left right = JObj [("e", JStr "op"), ("op", JObj
  [("k", JStr "primop"), ("name", JStr name)]), ("args", JArr [left, right]),
  ("result_reps", JArr [JStr "int64"])]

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
    ("type_reps", JArr [JStr "int64"]), ("update", JStr "reentrant")])]

documentFor :: String -> String -> JVal -> JVal -> JVal
documentFor workerName cmpOp thenArm elseArm =
  JObj [("bindings", JArr [entryFor workerName cmpOp thenArm elseArm])]

plusArm, minusArm, timesArm :: JVal
plusArm = arm "plusInt64#" (var first) (var second)
minusArm = arm "subInt64#" (var first) (var second)
timesArm = arm "timesInt64#" (var first) (var second)

base :: JVal
base = documentFor "rawEqCase64" "eqInt64#" plusArm minusArm

projectFor :: String -> JVal -> Either String Plan
projectFor name = projectInt64EqualityCasePlan (wantedFor name) method docHash sourceHash

project :: JVal -> Either String Plan
project = projectFor "rawEqCase64"

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused _ = False

roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted = acceptedFor "rawEqCase64"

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
-- source order (equality needs no swap), single ifeq spine, fall-through
-- else arm, taken then arm, long-bank writeback and the explicit
-- Abi RETURN 2 tail.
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
  [ ("physical eqInt64#", accepted base (\plan ->
      pCode plan == expected 2 4 plusOps minusOps && length (pCode plan) == 33))
  , ("physical neInt64# swaps arms", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" plusArm minusArm) (\plan ->
        pCode plan == expected 2 4 minusOps plusOps && length (pCode plan) == 33))
  , ("eq reversed arm direction", accepted
      (documentFor "rawEqCase64" "eqInt64#" minusArm plusArm) (\plan ->
        pCode plan == expected 2 4 minusOps plusOps))
  , ("ne reversed arm direction", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" minusArm plusArm) (\plan ->
        pCode plan == expected 2 4 plusOps minusOps))
  , ("eq times arms", accepted
      (documentFor "rawEqCase64" "eqInt64#" timesArm minusArm) (\plan ->
        pCode plan == expected 2 4 timesOps minusOps))
  , ("ne times arms", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" timesArm plusArm) (\plan ->
        pCode plan == expected 2 4 plusOps timesOps))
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
  , ("swapped arm formals", accepted
      (alter (altsPath ++ [Index 0, Key "rhs", Key "args"]) reverseArray base) (\plan ->
        pCode plan == expected 2 4 [OLLoad 4, OLLoad 2, OLAdd, OLStore 6] minusOps))
  , ("int64 literal arm endpoints", accepted
      (documentFor "rawEqCase64" "eqInt64#" (arm "plusInt64#" (var first) (ilit "-9223372036854775808"))
        (arm "subInt64#" (var first) (ilit "9223372036854775807"))) (\plan ->
        pCode plan == expected 2 4
          [OLLoad 2, OLdcLong (-9223372036854775808), OLAdd, OLStore 6]
          [OLLoad 2, OLdcLong 9223372036854775807, OLSub, OLStore 6]))
  , ("literal negative one", accepted
      (documentFor "rawEqCase64" "eqInt64#" (arm "plusInt64#" (var first) (ilit "-1")) minusArm) (\plan ->
        pCode plan == expected 2 4
          [OLLoad 2, OLdcLong (-1), OLAdd, OLStore 6] minusOps))
  , ("slots admission and bindings", accepted base (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
      && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
      && pWorker plan == WorkerIdent "main" "Main" "rawEqCase64" "v"
      && pMethod plan == MethodRef "hs/main/Main" "b7"
      && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("bind group", accepted (JObj [("bindings", JArr
      [JObj [("kind", JStr "bind"), ("binds", JArr [entryFor "rawEqCase64" "eqInt64#" plusArm minusArm])]])]) roundTrip)
  , ("same short name distinct ordinals", accepted sameName roundTrip)
  , ("key order irrelevant", accepted (reverseObjects base) roundTrip)
  , ("largest formal ordinal", accepted (alter (rhsPath ++ [Key "args", Index 0, Key "id"])
      (put "ord" (JNum "2147483647"))
      (alter (scrutPath ++ [Key "args", Index 0, Key "var"]) (put "ord" (JNum "2147483647")) base)) roundTrip)
  , ("global ordinal preserved at selection", accepted
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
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
      (scrut "eqInt64#" (var first) (var second))) base)
  , ("int comparison body", alter (scrutPath ++ [Key "op", Key "name"])
      (const (JStr "==#")) base)
  , ("capture", alter (rhsPath ++ [Key "free"]) (const (JArr [first])) base)
  , ("thunk", alter (rhsPath ++ [Key "update"]) (const (JStr "updatable")) base)
  , ("rhs constructor", alter (rhsPath ++ [Key "kind"]) (const (JStr "con")) base)
  , ("one formal", alter (rhsPath ++ [Key "args"]) (const (JArr [formal first])) base)
  , ("three formals", alter (rhsPath ++ [Key "args"])
      (const (JArr [formal first, formal second, formal binderId])) base)
  , ("duplicate formals", alter (rhsPath ++ [Key "args", Index 1]) (const (formal first)) base)
  , ("int formal", alter (rhsPath ++ [Key "args", Index 0, Key "reps"])
      (const (JArr [JStr "int"])) base)
  , ("word formal", alter (rhsPath ++ [Key "args", Index 0, Key "reps"])
      (const (JArr [JStr "word"])) base)
  , ("int result", alter (rhsPath ++ [Key "type_reps"]) (const (JArr [JStr "int"])) base)
  , ("word result", alter (rhsPath ++ [Key "type_reps"]) (const (JArr [JStr "word"])) base)
  , ("wrong top rep", alter (bindingPath ++ [Key "binder", Key "reps"])
      (const (JArr [JStr "int64"])) base)
  , ("int64 scrutinee result", alter (scrutPath ++ [Key "result_reps"])
      (const (JArr [JStr "int64"])) base)
  , ("int64 case binder", alter binderPath (const (JObj
      [("id", binderId), ("reps", JArr [JStr "int64"])])) base)
  , ("case binder duplicates formal", alter (binderPath ++ [Key "id"]) (const first) base)
  , ("case binder as scrutinee operand", alter (scrutPath ++ [Key "args", Index 0])
      (const (var binderId)) base)
  , ("int case binder as int64 arm operand", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 0])
      (const (var binderId)) base)
  , ("out of scope arm variable", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 0])
      (const (var (local "absent" "0"))) base)
  , ("ordinal decoy", alter (scrutPath ++ [Key "args", Index 0, Key "var", Key "ord"])
      (const (JNum "1")) base)
  , ("missing ordinal", alter (scrutPath ++ [Key "args", Index 0, Key "var"]) (dropKey "ord") base)
  , ("noncanonical ordinal", alter (scrutPath ++ [Key "args", Index 0, Key "var", Key "ord"])
      (const (JNum "01")) base)
  , ("ordinal above bound", alter (scrutPath ++ [Key "args", Index 0, Key "var", Key "ord"])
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
  , ("scrutinee int64 literal", alter (scrutPath ++ [Key "args", Index 0])
      (const (ilit "1")) base)
  , ("foreign scrutinee", alter (scrutPath ++ [Key "op", Key "k"]) (const (JStr "foreign")) base)
  , ("zero truth tag", alter (altsPath ++ [Index 0, Key "con", Key "lit", Key "value"])
      (const (JStr "0")) base)
  , ("int64 truth tag", alter (altsPath ++ [Index 0, Key "con", Key "lit", Key "type"])
      (const (JStr "int64")) base)
  , ("second truth tag", alter (altsPath ++ [Index 1, Key "con", Key "lit", Key "value"])
      (const (JStr "2")) base)
  , ("three alternatives", alter altsPath
      (const (JArr [alt True plusArm, alt True minusArm, alt False plusArm])) base)
  , ("missing default", alter altsPath (const (JArr [alt True plusArm])) base)
  , ("missing truth arm", alter altsPath (const (JArr [alt False minusArm])) base)
  , ("duplicate truth arm", alter altsPath
      (const (JArr [alt True plusArm, alt True minusArm])) base)
  , ("alt binds variables", alter (altsPath ++ [Index 0, Key "binders"])
      (const (JArr [formal binderId])) base)
  , ("algebraic case", alter (bodyPath ++ [Key "alt_type", Key "t"]) (const (JStr "alg")) base)
  , ("int64 case rep", alter (bodyPath ++ [Key "alt_type", Key "rep"]) (const (JStr "int64")) base)
  , ("call arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "app"), ("fun", first), ("args", JArr [var first])])) base)
  , ("bare variable arm", alter (altsPath ++ [Index 0, Key "rhs"]) (const (var first)) base)
  , ("bare literal arm", alter (altsPath ++ [Index 0, Key "rhs"]) (const (ilit "1")) base)
  , ("nested case arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "case")])) base)
  , ("let arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "let")])) base)
  , ("tick arm", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (JObj [("e", JStr "tick")])) base)
  , ("unsupported arm op", alter (altsPath ++ [Index 0, Key "rhs"])
      (const (arm "and#" (var first) (var second))) base)
  , ("int arm result", alter (altsPath ++ [Index 0, Key "rhs", Key "result_reps"])
      (const (JArr [JStr "int"])) base)
  , ("one arm argument", alter (altsPath ++ [Index 0, Key "rhs", Key "args"])
      (const (JArr [var first])) base)
  , ("three arm arguments", alter (altsPath ++ [Index 0, Key "rhs", Key "args"])
      (const (JArr [var first, var second, var first])) base)
  , ("int arm literal", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 0])
      (const (JObj [("lit", JObj [("l", JStr "number"),
        ("type", JStr "int"), ("value", JStr "1")])])) base)
  , ("arm literal above maxBound", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (ilit "9223372036854775808")) base)
  , ("arm literal below minBound", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (ilit "-9223372036854775809")) base)
  , ("noncanonical arm literal", alter (altsPath ++ [Index 0, Key "rhs", Key "args", Index 1])
      (const (ilit "01")) base)
  , ("ambiguous worker", alter [Key "bindings"]
      (const (JArr [entryFor "rawEqCase64" "eqInt64#" plusArm minusArm,
                    entryFor "rawEqCase64" "eqInt64#" minusArm plusArm])) base)
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("no top-level binding", JObj [("bindings", JArr [])])
  ]

refusalChecks :: [(String, Bool)]
refusalChecks = [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
  ++ [("ordered comparison scrutinee " ++ name, refused (project
        (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr name)) base)))
      | name <- ["ltInt64#", "leInt64#", "gtInt64#", "geInt64#"]]
  ++ [("arithmetic scrutinee " ++ name, refused (project
        (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr name)) base)))
      | name <- ["plusInt64#", "subInt64#", "timesInt64#", "and#"]]
  ++ [("int equality scrutinee stays separate", refused (project
        (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr "==#")) base)))]
  ++ [("bank mapping " ++ show (x, y), refused
      (projectInt64EqualityCasePlan (wantedFor "rawEqCase64") (method {msBankX = x, msBankY = y}) docHash sourceHash base))
      | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2, 1), (2147483648, 1)]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectInt64EqualityCasePlan (wantedFor "rawEqCase64") method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused
        (projectInt64EqualityCasePlan (wantedFor "rawEqCase64") method docHash "not-a-hash" base))
     ,("bad method name", refused
        (projectInt64EqualityCasePlan (wantedFor "rawEqCase64") (method {msName = "bwrong"}) docHash sourceHash base))
     ,("bare method name", refused
        (projectInt64EqualityCasePlan (wantedFor "rawEqCase64") (method {msName = "b"}) docHash sourceHash base))
     ,("bad owner shape", refused
        (projectInt64EqualityCasePlan (wantedFor "rawEqCase64") (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("unknown namespace", refused
        (projectInt64EqualityCasePlan (WantedWorker "main" "Main" "rawEqCase64" "c") method docHash sourceHash base))
     ,("empty wanted identity", refused
        (projectInt64EqualityCasePlan (wantedFor "") method docHash sourceHash base))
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

-- Physical execution uses signed Int64 addition/subtraction/multiplication
-- and LCmp; the independent oracles below use Int64 cross-checked against
-- Integer. Only forward targets in the remaining suffix are interpreted, so
-- the small model terminates without trusting a mutable program counter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan x y = go (pCode plan) [] [] (x, y)
  where
    targetCode :: String -> [Op] -> Either String [Op]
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
    go (OLALoad : ops) (Small n : BankValue : stack) locals bank
      | n == 0 = go ops (Wide (fst bank) : stack) locals bank
      | n == 1 = go ops (Wide (snd bank) : stack) locals bank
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
      go ops stack locals (n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

edgeValues :: [Int64]
edgeValues = [minBound, minBound + 1, -1, 0, 1, 2, 7, maxBound - 1, maxBound]

-- Equality modeled independently with Integer: the admitted plan must
-- execute the matching arm.
cmpModel :: String -> Int64 -> Int64 -> Bool
cmpModel name x y = case name of
  "eqInt64#" -> xi == yi
  "neInt64#" -> xi /= yi
  _ -> error "unknown comparison"
  where
    xi = toInteger x
    yi = toInteger y

armModel :: String -> Int64 -> Int64 -> Int64
armModel name x y = case name of
  "plusInt64#" -> fromInteger (xi + yi)
  "subInt64#" -> fromInteger (xi - yi)
  "timesInt64#" -> fromInteger (xi * yi)
  _ -> error "unknown arm"
  where
    xi = toInteger x
    yi = toInteger y

-- The branch decision always reads the scrutinee inputs (x, y); only the
-- arm leaves read the selected operands (a, b).
sourceResult :: String -> String -> String -> Int64 -> Int64 -> Int64 -> Int64 -> Int64
sourceResult cmpOp thenOp elseOp x y a b =
  armModel (if cmpModel cmpOp x y then thenOp else elseOp) a b

modelPairs :: [(Int64, Int64)]
modelPairs = [(7, 2), (2, 7), (7, 7), (0, 0), (0, 1), (1, 0),
  (0, -1), (-1, 0), (-3, 5), (5, -3),
  (minBound, maxBound), (maxBound, minBound),
  (minBound, minBound), (maxBound, maxBound)]

modelChecks :: [(String, Bool)]
modelChecks =
  [("equality model " ++ cmpOp ++ "/" ++ thenOp ++ "/" ++ elseOp
    ++ " operands " ++ show (i, j) ++ " input " ++ show (x, y),
    let a = inputAt i x y
        b = inputAt j x y
    in accepted (documentFor "rawEqCase64" cmpOp
          (arm thenOp (var (identAt i)) (var (identAt j)))
          (arm elseOp (var (identAt i)) (var (identAt j))))
        (\plan -> runPlan plan x y == Right (sourceResult cmpOp thenOp elseOp x y a b, y)))
  | cmpOp <- ["eqInt64#", "neInt64#"]
  , (thenOp, elseOp) <- [("plusInt64#", "subInt64#"), ("subInt64#", "timesInt64#"),
      ("timesInt64#", "plusInt64#")]
  , i <- [0, 1], j <- [0, 1], (x, y) <- modelPairs]
  where
    identAt :: Int -> JVal
    identAt 0 = first
    identAt _ = second
    inputAt :: Int -> Int64 -> Int64 -> Int64
    inputAt 0 x _ = x
    inputAt _ _ y = y

-- The native Int64 operators must coincide with the Integer model on
-- every edge pair; modelChecks then test the plan against one of them.
agreeChecks :: [(String, Bool)]
agreeChecks =
  [("agree " ++ cmpOp ++ " " ++ show (x, y), intCmp cmpOp x y == cmpModel cmpOp x y)
  | cmpOp <- ["eqInt64#", "neInt64#"], x <- edgeValues, y <- edgeValues]
  ++ [("agree " ++ armOp ++ " " ++ show (x, y), intArm armOp x y == armModel armOp x y)
  | armOp <- ["plusInt64#", "subInt64#", "timesInt64#"], x <- edgeValues, y <- edgeValues]
  where
    intCmp :: String -> Int64 -> Int64 -> Bool
    intCmp name x y = case name of
      "eqInt64#" -> x == y
      "neInt64#" -> x /= y
      _ -> error "unknown comparison"
    intArm :: String -> Int64 -> Int64 -> Int64
    intArm name x y = case name of
      "plusInt64#" -> x + y
      "subInt64#" -> x - y
      "timesInt64#" -> x * y
      _ -> error "unknown arm"

wrapChecks :: [(String, Bool)]
wrapChecks =
  [ ("minus wraps below zero", accepted
      (documentFor "rawEqCase64" "eqInt64#" (arm "subInt64#" (var first) (var second)) minusArm)
      (\plan -> runPlan plan 0 1 == Right (minBound + maxBound, 1)))
  , ("plus wraps above maxBound", accepted
      (documentFor "rawEqCase64" "eqInt64#" (arm "plusInt64#" (var first) (var second)) minusArm)
      (\plan -> runPlan plan maxBound 1 == Right (minBound, 1)))
  , ("times high-bit wrap", accepted
      (documentFor "rawEqCase64" "eqInt64#" (arm "timesInt64#" (var first) (ilit "2")) minusArm)
      (\plan -> runPlan plan minBound 1 == Right (0, 1)))
  , ("equal pair takes then for eq", accepted
      (documentFor "rawEqCase64" "eqInt64#" plusArm minusArm)
      (\plan -> runPlan plan 5 5 == Right (10, 5)))
  , ("equal pair takes else for ne", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" plusArm minusArm)
      (\plan -> runPlan plan 5 5 == Right (0, 5)))
  , ("unequal pair takes else for eq", accepted
      (documentFor "rawEqCase64" "eqInt64#" plusArm minusArm)
      (\plan -> runPlan plan 5 6 == Right (-1, 6)))
  , ("unequal pair takes then for ne", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" plusArm minusArm)
      (\plan -> runPlan plan 5 6 == Right (11, 6)))
  ]

-- Edges: minBound/maxBound/equal pairs must select the equality-correct arm.
edgeChecks :: [(String, Bool)]
edgeChecks =
  [("edge minBound/maxBound unequal takes else for eq", accepted base (\plan ->
    runPlan plan minBound maxBound == Right (minBound - maxBound, maxBound)))
  ,("edge maxBound/minBound unequal takes then for ne", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" plusArm minusArm)
      (\plan -> runPlan plan maxBound minBound == Right (maxBound + minBound, minBound)))
  ,("edge minBound/minBound equal takes then for eq", accepted base (\plan ->
    runPlan plan minBound minBound == Right (minBound + minBound, minBound)))
  ,("edge maxBound/maxBound equal takes else for ne", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" plusArm minusArm)
      (\plan -> runPlan plan maxBound maxBound == Right (maxBound - maxBound, maxBound)))
  ,("edge -1/0 unequal takes else for eq", accepted base (\plan ->
    runPlan plan (-1) 0 == Right (-1, 0)))
  ,("edge 0/0 equal takes then for ne-swapped arms", acceptedFor "rawNeCase64"
      (documentFor "rawNeCase64" "neInt64#" minusArm plusArm)
      (\plan -> runPlan plan 0 0 == Right (0, 0)))
  ]

crossChecks :: [(String, Bool)]
crossChecks =
  [ ("direct equality body stays separate", refused
      (projectInt64EqualityCasePlan (wantedFor "rawDirect64") method docHash sourceHash directDoc))
  , ("int equality scrutinee stays separate", refused (project
      (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr "==#")) base)))
  , ("int64 order scrutinee stays separate", refused (project
      (alter (scrutPath ++ [Key "op", Key "name"]) (const (JStr "ltInt64#")) base)))
  ]
  where
    directDoc = JObj [("bindings", JArr [JObj
      [("binder", JObj [("exported", JBool True), ("id", globalFor "rawDirect64"),
        ("reps", JArr [JStr "lifted"])]),
       ("rhs", JObj [("args", JArr [formal first, formal second]), ("body", JObj
          [("args", JArr [var first, var second]), ("e", JStr "op")
          ,("op", JObj [("k", JStr "primop"), ("name", JStr "eqInt64#")])
          ,("result_reps", JArr [JStr "int"])])
        ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
        ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]])]

main :: IO ()
main = do
  let checks = positiveChecks ++ refusalChecks ++ layoutChecks
        ++ modelChecks ++ agreeChecks ++ wrapChecks ++ edgeChecks ++ crossChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Int64EqualityCaseCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
