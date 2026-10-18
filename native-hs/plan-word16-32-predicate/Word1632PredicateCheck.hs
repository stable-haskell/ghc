-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source admission and physical-method model checks. Synthetic
-- documents deliberately omit the caller's full-document validation envelope;
-- they are neither frontend exports nor an independent native oracle.
-- The physical model executes banks/locals/typed stack/forward control flow;
-- expected results independently use the six mathematical comparisons on
-- canonical zero-extended inputs, including both sized high-bit boundaries.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-word16-32-predicate, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. Use the existing bounded resource/sandbox runner.
-- GHC compilation, fresh fixture capture and native/JAR execution are UNRUN.
module Main (main) where

import Data.List (findIndex, sort)
import Data.Int (Int64)
import Word1632Predicate (projectWord1632PredicatePlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawLtWord16" "v"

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
  ("name", JStr "rawLtWord16"), ("ns", JStr "v"), ("unit", JStr "main")]

data Width = W16 | W32
  deriving (Eq, Show)

sourceRep :: Width -> String
sourceRep W16 = "word16"
sourceRep W32 = "word32"

upperBound :: Width -> Int64
upperBound W16 = 65535
upperBound W32 = 4294967295

var, arg :: JVal -> JVal
var ident = JObj [("var", ident)]
arg = argFor W16

argFor :: Width -> JVal -> JVal
argFor width ident = JObj [("id", ident), ("reps", JArr [JStr (sourceRep width)])]

entry :: String -> [JVal] -> JVal
entry = entryFor W16

entryFor :: Width -> String -> [JVal] -> JVal
entryFor width operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argFor width first, argFor width second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op"),
       ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document = documentFor W16

documentFor :: Width -> String -> [JVal] -> JVal
documentFor width operation operands = JObj [("bindings", JArr [entryFor width operation operands])]

base :: JVal
base = document "ltWord16#" [var first, var second]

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
project = projectWord1632PredicatePlan wanted method docHash sourceHash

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

operations :: [(Width, String, [Op], String -> Op, Integer, Integer, Int64 -> Int64 -> Bool)]
operations =
  [(W16, "eqWord16#", [OLLoad 2, OLLoad 4], OIfeq, 1, 0, (==)),
   (W16, "neWord16#", [OLLoad 2, OLLoad 4], OIfeq, 0, 1, (/=)),
   (W16, "ltWord16#", [OLLoad 2, OLLoad 4], OIflt, 1, 0, (<)),
   (W16, "leWord16#", [OLLoad 4, OLLoad 2], OIflt, 0, 1, (<=)),
   (W16, "gtWord16#", [OLLoad 4, OLLoad 2], OIflt, 1, 0, (>)),
   (W16, "geWord16#", [OLLoad 2, OLLoad 4], OIflt, 0, 1, (>=)),
   (W32, "eqWord32#", [OLLoad 2, OLLoad 4], OIfeq, 1, 0, (==)),
   (W32, "neWord32#", [OLLoad 2, OLLoad 4], OIfeq, 0, 1, (/=)),
   (W32, "ltWord32#", [OLLoad 2, OLLoad 4], OIflt, 1, 0, (<)),
   (W32, "leWord32#", [OLLoad 4, OLLoad 2], OIflt, 0, 1, (<=)),
   (W32, "gtWord32#", [OLLoad 4, OLLoad 2], OIflt, 1, 0, (>)),
   (W32, "geWord32#", [OLLoad 2, OLLoad 4], OIflt, 0, 1, (>=))]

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

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical unsigned sized comparison " ++ name, accepted (documentFor width name [var first, var second])
      (\plan -> pCode plan == expectedCode loads branch taken fall
        && length (pCode plan) == 29 && length [() | OLabel _ _ <- pCode plan] == 3 && roundTrip plan))
  | (width, name, loads, branch, taken, fall, _) <- operations]
  ++ [("fixed slots and ABI", accepted base (\plan -> pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]))
     ,("bound worker/method/hashes/v1", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawLtWord16" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     ,("same name different ordinal full matching", accepted sameName roundTrip)
     ,("max local ordinal full matching", accepted (changeFirst "ord" (JNum "2147483647")) roundTrip)
     ,("consistent local rename", accepted (changeFirst "name" (JStr "renamed")) roundTrip)
     ,("top canonical ordinal", accepted
        (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ,("bind-group top selection", accepted (JObj [("bindings", JArr
        [JObj [("kind", JStr "bind"), ("rec", JBool False),
          ("binds", JArr [entry "ltWord16#" [var first, var second]])]])]) roundTrip)
     ,("object order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("existing uppercase hex contract", case projectWord1632PredicatePlan wanted method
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

-- Complete physical model: no source-op shortcut. Each actual opcode
-- dispatch consumes one bounded step; branch targets must be forward labels.
-- Label metadata is independently compared with initialized long locals.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan left right = go (length code + 1) 0 [] [] (left, right)
  where
    code = pCode plan
    go :: Int -> Int -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go fuel pc stack locals bank
      | fuel <= 0 = Left "physical model instruction bound"
      | otherwise = case (drop pc code, stack) of
          (OLabel _ initialized : _, [])
            | initialized == sort (0 : 1 : map fst locals) -> next [] locals bank
          (OALoad 1 : _, _) -> next (FiberValue : stack) locals bank
          (OGetField : _, FiberValue : rest) -> next (BankValue : rest) locals bank
          (OLdcInt n : _, _) -> next (Small n : stack) locals bank
          (OLdcLong n : _, _) -> next (Wide (fromInteger n) : stack) locals bank
          (OLALoad : _, Small 0 : BankValue : rest) -> next (Wide (fst bank) : rest) locals bank
          (OLALoad : _, Small 1 : BankValue : rest) -> next (Wide (snd bank) : rest) locals bank
          (OLStore slot : _, Wide n : rest) ->
            next rest ((slot, n) : filter ((/= slot) . fst) locals) bank
          (OLLoad slot : _, _) -> case lookup slot locals of
            Nothing -> Left "physical model uninitialized local"
            Just n -> next (Wide n : stack) locals bank
          (OLCmp : _, Wide r : Wide l : rest) ->
            next (Small (if l < r then -1 else if l > r then 1 else 0) : rest) locals bank
          (OIfeq target : _, Small n : rest) ->
            if n == 0 then jump target rest else next rest locals bank
          (OIflt target : _, Small n : rest) ->
            if n < 0 then jump target rest else next rest locals bank
          (OGoto target : _, _) -> jump target stack
          (OLAStore : _, Wide n : Small 0 : BankValue : rest) -> next rest locals (n, snd bank)
          (OIReturn : _, [Small 2]) | pc == length code - 1 -> Right bank
          _ -> Left "unsupported or malformed physical predicate ABI"
      where
        next = go (fuel - 1) (pc + 1)
        jump target rest = case findIndex (isLabel target) code of
          Just destination | destination > pc -> go (fuel - 1) destination rest locals bank
          _ -> Left "physical model non-forward or missing label"
    isLabel target (OLabel name _) = target == name
    isLabel _ _ = False

modelInputs :: Width -> [Int64]
modelInputs width = [0, 1, 2, 3, 7, 63, 64, half - 1, half, half + 1, top - 1, top]
  where
    top = upperBound width
    half = (top + 1) `div` 2

modelChecks :: [(String, Bool)]
modelChecks =
  [("unsigned sized physical comparison " ++ name ++ " " ++ show (left, right),
      accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan plan left right == Right (if reference left right then 1 else 0, right)))
  | (width, name, _, _, _, _, reference) <- operations, left <- modelInputs width, right <- modelInputs width]
  ++ [("model detects inverted result arms " ++ name,
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan (plan {pCode = map invert (pCode plan)}) half (half - 1)
            == Right (if reference half (half - 1) then 0 else 1, half - 1)))
      | (width, name, _, _, _, _, reference) <- operations
      , let half = (upperBound width + 1) `div` 2]
  ++ [("model detects wrong operand order " ++ name,
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan (plan {pCode = map swapLoad (pCode plan)}) 2 7
            == Right (if reference 7 2 then 1 else 0, 7)))
      | (width, name, _, _, _, _, reference) <- operations
      , take 2 name `elem` ["lt", "le", "gt", "ge"]]
  ++ [("explicit high-bit/equality edge " ++ show (name, left, right),
        accepted (documentFor width name [var first, var second]) (\plan -> runPlan plan left right == Right (expected, right)))
      | (width, name, left, right, expected) <-
          [(W16, "ltWord16#", 32767, 32768, 1), (W16, "ltWord16#", 32768, 32767, 0),
           (W16, "gtWord16#", 65535, 0, 1), (W16, "geWord16#", 65535, 65535, 1),
           (W16, "eqWord16#", 32768, 32768, 1), (W16, "neWord16#", 32768, 32768, 0),
           (W32, "ltWord32#", 2147483647, 2147483648, 1), (W32, "ltWord32#", 2147483648, 2147483647, 0),
           (W32, "gtWord32#", 4294967295, 0, 1), (W32, "geWord32#", 4294967295, 4294967295, 1),
           (W32, "eqWord32#", 2147483648, 2147483648, 1), (W32, "neWord32#", 2147483648, 2147483648, 0)]]
  where
    invert (OLdcLong 0) = OLdcLong 1
    invert (OLdcLong 1) = OLdcLong 0
    invert operation = operation
    swapLoad (OLLoad 2) = OLLoad 4
    swapLoad (OLLoad 4) = OLLoad 2
    swapLoad operation = operation

-- Other-width formal relabeling cannot override the source operation's row.
-- Physical gt/le load reversal never permits source operand permutation.
sourceChecks :: [(String, Bool)]
sourceChecks =
  [("per-op source swap refuses " ++ name, refused (project (documentFor width name [var second, var first])))
  | (width, name, _, _, _, _, _) <- operations]
  ++ [("per-op repeated formal refuses " ++ name, refused (project (documentFor width name [var first, var first])))
      | (width, name, _, _, _, _, _) <- operations]
  ++ [("per-op result rep refuses " ++ name ++ " " ++ rep,
        refused (project (alter path (put key (JArr [JStr rep])) (documentFor width name [var first, var second]))))
      | (width, name, _, _, _, _, _) <- operations
      , (path, key) <- [(rhsPath, "type_reps"), (bodyPath, "result_reps")]
      , rep <- ["word16", "word32", "int16", "int32", "word", "float"]]
  ++ [("per-op formal rep refuses " ++ name ++ " " ++ rep,
        refused (project (alter path (put "reps" (JArr [JStr rep])) (documentFor width name [var first, var second]))))
      | (width, name, _, _, _, _, _) <- operations
      , path <- [formalPath, rhsPath ++ [Key "args", Index 1]]
      , rep <- ["int", "word", "int16", "int32", "word8", "word64", sourceRep (other width)]]
  ++ [("consistent wrong-width formals refuse " ++ name,
        refused (project (relabel (sourceRep (other width)) (documentFor width name [var first, var second]))))
      | (width, name, _, _, _, _, _) <- operations]
  where
    other W16 = W32
    other W32 = W16
    relabel rep = alter formalPath (put "reps" (JArr [JStr rep]))
      . alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr rep]))

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [("reversed ordered operands", document "gtWord16#" [var second, var first])
  ,("repeated operand", document "ltWord16#" [var first, var first])
  ,("literal operand", document "ltWord16#" [var first, JObj [("lit", JObj
      [("l", JStr "number"), ("type", JStr "word16"), ("value", JStr "1")])]])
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
      [entry "ltWord16#" [var first, var second], entry "eqWord16#" [var first, var second]])])
  ,("ordinal ambiguity", JObj [("bindings", JArr [entry "ltWord16#" [var first, var second],
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entry "ltWord16#" [var first, var second])])])
  ,("operand extra field", alter operandPath (put "extra" (JBool True)) base)
  ,("operand duplicate var", alter operandPath (duplicate "var" first) base)]
  ++ [("missing required " ++ name, alter path (dropKey name) base)
      | (path, names) <- [(bindingPath, ["binder", "rhs"]), (rhsPath, ["args", "body", "kind", "type_reps", "update"]),
          (bodyPath, ["args", "e", "op", "result_reps"]), (formalPath, ["id", "reps"])]
      , name <- names]
  ++ [("duplicate shape " ++ show path, alter path (duplicate key value) base)
      | (path, key, value) <- [([], "bindings", JArr []), (bindingPath, "rhs", JObj []),
          (rhsPath, "body", JObj []), (bodyPath, "e", JStr "op"), (formalPath, "id", first),
          (formalPath ++ [Key "id"], "name", JStr "x"), (bodyPath ++ [Key "op"], "name", JStr "ltWord16#")]]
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
      | (path, name, reps) <-
          [(formalPath, "reps", ["int", "word", "int16", "word8", "word32", "word64", "float", "void"]),
           (rhsPath ++ [Key "args", Index 1], "reps", ["int", "word", "int16", "word8", "word32", "word64", "float", "void"]),
           (rhsPath, "type_reps", ["word16", "word", "int16", "word32", "word64", "float", "lifted", "void"]),
           (bodyPath, "result_reps", ["word16", "word", "int16", "word32", "word64", "float", "lifted", "void"])]
      , rep <- reps]
  ++ [("wrong top reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word16"])) base)
     ,("empty rep list", alter formalPath (put "reps" (JArr [])) base)
     ,("multi rep list", alter bodyPath (put "result_reps" (JArr [JStr "int", JStr "int"])) base)]
  ++ [("wrong update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("nested body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "lit", "tick"]]
  ++ [("different primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["eqInt16#", "neInt16#", "ltInt16#", "leInt16#", "gtInt16#", "geInt16#",
          "eqInt32#", "neInt32#", "ltInt32#", "leInt32#", "gtInt32#", "geInt32#",
          "eqWord8#", "ltWord8#", "eqWord64#", "eqWord#", "ltWord#", "<#", "==#",
          "plusWord16#", "subWord16#", "timesWord16#", "narrow16Word#", "word16ToWord#"]]

  ++ [("formal arity " ++ show (length args), alter rhsPath (put "args" (JArr args)) base)
      | args <- [[], [arg first], [arg first, arg second, arg (local "z" "0")]]]
  ++ [("operand arity " ++ show (length args), alter bodyPath (put "args" (JArr args)) base)
      | args <- [[], [var first], [var first, var second, var first]]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed bank refusal " ++ show (x, y), refused
      (projectWord1632PredicatePlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2)]]
  ++ [("hash refusal " ++ show hash, refused (projectWord1632PredicatePlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectWord1632PredicatePlan wanted method docHash "bad" base))]
  ++ [("method name refusal " ++ name, refused
        (projectWord1632PredicatePlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["", "b", "b-1", "b+1", "entry", "b\x0661"]]
  ++ [("method owner refusal " ++ owner, refused
        (projectWord1632PredicatePlan wanted (method {msOwner = owner}) docHash sourceHash base))
      | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity refusal " ++ name, refused (projectWord1632PredicatePlan different method docHash sourceHash base))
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
    ,("LONG branch condition", refused (validatePlan (plan {pCode = map (\op -> if op == OLCmp then OLSub else op) (pCode plan)})))
    ,("wrong result store type", refused (validatePlan (plan {pCode = map (\op -> if op == OLdcLong 0 then OLdcInt 0 else op) (pCode plan)})))
    ,("false join initialization", refused (validatePlan (plan {pCode = map badJoin (pCode plan)})))
    ,("backward predicate branch", refused (validatePlan (plan {pCode = map backward (pCode plan)})))
    ,("nonempty branch stack", refused (validatePlan (plan {pCode = concatMap dirtyJump (pCode plan)})))
    ,("unknown gate typed refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = "native-plan-unknown"}})))
    ,("unknown gate original ops structural decode then typed refusal", case parseJson (encodePlan (plan
        {pAdmission = (pAdmission plan) {aGate = "native-plan-unknown"}})) >>= decodePlan of
          Left _ -> False
          Right decoded -> refused (validatePlan decoded))
    ,("return code malformed", case reverse (pCode plan) of
       [] -> False -- Unexpected empty code must fail this control.
       _ : prefix -> refused (validatePlan (plan {pCode = reverse prefix ++ [OLdcInt 0, OIReturn]})))
    ,("instruction cap", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ,("slot cap", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    ]
  where
    badJoin (OLabel "predicate_join" initialized) = OLabel "predicate_join" (filter (/= 6) initialized)
    badJoin operation = operation
    backward (OIflt _) = OIflt "entry"
    backward operation = operation
    dirtyJump operation@(OGoto _) = [OLdcLong 0, operation]
    dirtyJump operation = [operation]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ sourceChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word1632PredicateCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
