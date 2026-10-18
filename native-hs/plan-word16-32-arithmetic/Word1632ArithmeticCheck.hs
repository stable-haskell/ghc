-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source admission and physical-method model checks. Synthetic
-- documents deliberately omit the caller's full-document validation envelope;
-- they are neither frontend exports nor an independent native oracle.
-- The model interprets the emitted bank/locals/stack and JVM Int64 operations;
-- expected results independently use Integer arithmetic modulo 2^16/2^32.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-word16-32-arithmetic, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. Use the existing bounded resource/sandbox runner.
-- GHC compilation, fresh fixture capture and native/JAR execution are UNRUN.
module Main (main) where

import Data.Bits ((.&.))
import Data.Int (Int64)
import Word1632Arithmetic (projectWord1632ArithmeticPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawPlusWord16" "v"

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
  ("name", JStr "rawPlusWord16"), ("ns", JStr "v"), ("unit", JStr "main")]

data Width = W16 | W32
  deriving (Eq, Show)

sourceRep :: Width -> String
sourceRep W16 = "word16"
sourceRep W32 = "word32"

modulus :: Width -> Integer
modulus W16 = 65536
modulus W32 = 4294967296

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
       ("result_reps", JArr [JStr (sourceRep width)])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr (sourceRep width)]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document = documentFor W16

documentFor :: Width -> String -> [JVal] -> JVal
documentFor width operation operands = JObj [("bindings", JArr [entryFor width operation operands])]

base :: JVal
base = document "plusWord16#" [var first, var second]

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
project = projectWord1632ArithmeticPlan wanted method docHash sourceHash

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

operations :: [(Width, String, Op, Integer -> Integer -> Integer)]
operations =
  [(W16, "plusWord16#", OLAdd, (+)), (W16, "subWord16#", OLSub, (-)), (W16, "timesWord16#", OLMul, (*)),
   (W32, "plusWord32#", OLAdd, (+)), (W32, "subWord32#", OLSub, (-)), (W32, "timesWord32#", OLMul, (*))]

expectedCode :: Integer -> Op -> [Op]
expectedCode mask operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLLoad 4, operation, OLdcLong mask, OLAnd, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical unsigned-width " ++ name, accepted (documentFor width name [var first, var second])
      (\plan -> pCode plan == expectedCode (modulus width - 1) operation && length (pCode plan) == 24 && roundTrip plan))
  | (width, name, operation, _) <- operations]
  ++ [("fixed slots and ABI", accepted base (\plan -> pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]))
     ,("bound worker/method/hashes/v1.1", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawPlusWord16" "v"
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
          ("binds", JArr [entry "plusWord16#" [var first, var second]])]])]) roundTrip)
     ,("object order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("existing uppercase hex contract", case projectWord1632ArithmeticPlan wanted method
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
-- AND zero-extends the result to its source width. Bank1 is unchanged.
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

-- Independent reference reduces Integer arithmetic modulo the source
-- width; the interpreter above uses signed Int64 arithmetic and bitwise AND.
unsigned :: Width -> Integer -> Int64
unsigned width number = fromInteger (number `mod` modulus width)

modelInputs :: Width -> [Int64]
modelInputs width = map fromInteger
  [0, 1, 2, 3, 7, 63, 64, half - 1, half, half + 1, top - 1, top]
  where
    half = modulus width `div` 2
    top = modulus width - 1

modelChecks :: [(String, Bool)]
modelChecks =
  [("Integer modulo vs physical " ++ name ++ " " ++ show (left, right),
      accepted (documentFor width name [var first, var second]) (\plan ->
        runPlan plan left right == Right (unsigned width (reference (toInteger left) (toInteger right)), right)))
  | (width, name, _, reference) <- operations, left <- modelInputs width, right <- modelInputs width]
  ++ [("explicit wrap/order edge " ++ show (name, left, right),
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan plan left right == Right (expected, right)))
      | (width, name, left, right, expected) <-
          [(W16, "plusWord16#", 65535, 1, 0), (W16, "subWord16#", 0, 1, 65535),
           (W16, "timesWord16#", 65535, 65535, 1), (W16, "timesWord16#", 32768, 2, 0),
           (W16, "subWord16#", 7, 2, 5), (W16, "subWord16#", 2, 7, 65531),
           (W32, "plusWord32#", 4294967295, 1, 0), (W32, "subWord32#", 0, 1, 4294967295),
           (W32, "timesWord32#", 4294967295, 4294967295, 1), (W32, "timesWord32#", 2147483648, 2, 0),
           (W32, "subWord32#", 7, 2, 5), (W32, "subWord32#", 2, 7, 4294967291)]]
  ++ [("model detects removed mask " ++ show width,
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan (plan {pCode = filter (`notElem` [OLdcLong mask, OLAnd]) (pCode plan)}) top 1
            == Right (top + 1, 1)))
      | (width, name) <- [(W16, "plusWord16#"), (W32, "plusWord32#")]
      , let mask = modulus width - 1
      , let top = fromInteger mask]
  ++ [("model detects truncated sign-bit mask " ++ show width,
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan (plan {pCode = map (\op -> if op == OLdcLong mask then OLdcLong (mask `div` 2) else op) (pCode plan)}) half 0
            == Right (0, 0)))
      | (width, name) <- [(W16, "plusWord16#"), (W32, "plusWord32#")]
      , let mask = modulus width - 1
      , let half = fromInteger (modulus width `div` 2)]
  ++ [("model detects reversed subtraction " ++ show width,
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan (plan {pCode = map swapLoad (pCode plan)}) 7 2 == Right (unsigned width (-5), 2)))
      | (width, name) <- [(W16, "subWord16#"), (W32, "subWord32#")]]
  where
    swapLoad (OLLoad 2) = OLLoad 4
    swapLoad (OLLoad 4) = OLLoad 2
    swapLoad operation = operation

-- Every operation must bind all four rep locations to its own table row.
-- Changing every rep consistently still cannot turn the original op into
-- its other-width counterpart; this is not an externally chosen width.
widthChecks :: [(String, Bool)]
widthChecks =
  [("row-bound rep " ++ name ++ " " ++ show path ++ " " ++ rep,
      refused (project (alter path (put key (JArr [JStr rep])) (documentFor width name [var first, var second]))))
  | (width, name, _, _) <- operations
  , (path, key) <- [(formalPath, "reps"), (rhsPath ++ [Key "args", Index 1], "reps"),
      (rhsPath, "type_reps"), (bodyPath, "result_reps")]
  , rep <- ["int16", "int32", "word8", "word64", "word", "int", sourceRep (other width)]]
  ++ [("consistent other-width relabel refuses " ++ name,
        refused (project (relabel (sourceRep (other width)) (documentFor width name [var first, var second]))))
      | (width, name, _, _) <- operations]
  ++ [("source order refuses " ++ name, refused (project (documentFor width name [var second, var first])))
      | (width, name, _, _) <- operations]
  ++ [("repeated source arg refuses " ++ name, refused (project (documentFor width name [var first, var first])))
      | (width, name, _, _) <- operations]
  ++ [("literal source arg refuses " ++ name, refused (project (documentFor width name
        [var first, JObj [("lit", JObj [("l", JStr "number"), ("type", JStr (sourceRep width)), ("value", JStr "1")])]])))
      | (width, name, _, _) <- operations]
  ++ [("capture refuses " ++ name, refused (project (alter rhsPath (put "free" (JArr [first]))
        (documentFor width name [var first, var second]))))
      | (width, name, _, _) <- operations]
  ++ [("update refuses " ++ name, refused (project (alter rhsPath (put "update" (JStr "updatable"))
        (documentFor width name [var first, var second]))))
      | (width, name, _, _) <- operations]
  ++ [("nested body refuses " ++ name, refused (project (alter bodyPath (put "e" (JStr "case"))
        (documentFor width name [var first, var second]))))
      | (width, name, _, _) <- operations]
  where
    other W16 = W32
    other W32 = W16
    relabel rep = alter formalPath (put "reps" (JArr [JStr rep]))
      . alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr rep]))
      . alter rhsPath (put "type_reps" (JArr [JStr rep]))
      . alter bodyPath (put "result_reps" (JArr [JStr rep]))

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [("reversed ordered operands", document "subWord16#" [var second, var first])
  ,("repeated operand", document "plusWord16#" [var first, var first])
  ,("literal operand", document "plusWord16#" [var first, JObj [("lit", JObj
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
      [entry "plusWord16#" [var first, var second], entry "timesWord16#" [var first, var second]])])
  ,("ordinal ambiguity", JObj [("bindings", JArr [entry "plusWord16#" [var first, var second],
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entry "plusWord16#" [var first, var second])])])
  ,("operand extra field", alter operandPath (put "extra" (JBool True)) base)
  ,("operand duplicate var", alter operandPath (duplicate "var" first) base)]
  ++ [("missing required " ++ name, alter path (dropKey name) base)
      | (path, names) <- [(bindingPath, ["binder", "rhs"]), (rhsPath, ["args", "body", "kind", "type_reps", "update"]),
          (bodyPath, ["args", "e", "op", "result_reps"]), (formalPath, ["id", "reps"])]
      , name <- names]
  ++ [("duplicate shape " ++ show path, alter path (duplicate key value) base)
      | (path, key, value) <- [([], "bindings", JArr []), (bindingPath, "rhs", JObj []),
          (rhsPath, "body", JObj []), (bodyPath, "e", JStr "op"), (formalPath, "id", first),
          (formalPath ++ [Key "id"], "name", JStr "x"), (bodyPath ++ [Key "op"], "name", JStr "plusWord16#")]]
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
      , rep <- ["int", "word", "int16", "word32", "word64", "float", "lifted", "void"]]
  ++ [("wrong top reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word16"])) base)
     ,("empty rep list", alter formalPath (put "reps" (JArr [])) base)
     ,("multi rep list", alter bodyPath (put "result_reps" (JArr [JStr "word16", JStr "word16"])) base)]
  ++ [("wrong update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("nested body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "lit", "tick"]]
  ++ [("different primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["plusWord#", "minusWord#", "timesWord#", "plusInt16#", "subInt16#", "timesInt16#", "plusWord64#",
          "narrow16Word#", "wordToWord16#", "notWord16#", "plusWord16", "uncheckedShiftLWord16#"]]
  ++ [("formal arity " ++ show (length args), alter rhsPath (put "args" (JArr args)) base)
      | args <- [[], [arg first], [arg first, arg second, arg (local "z" "0")]]]
  ++ [("operand arity " ++ show (length args), alter bodyPath (put "args" (JArr args)) base)
      | args <- [[], [var first], [var first, var second, var first]]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed bank refusal " ++ show (x, y), refused
      (projectWord1632ArithmeticPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2)]]
  ++ [("hash refusal " ++ show hash, refused (projectWord1632ArithmeticPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectWord1632ArithmeticPlan wanted method docHash "bad" base))]
  ++ [("method name refusal " ++ name, refused
        (projectWord1632ArithmeticPlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["", "b", "b-1", "b+1", "entry", "b\x0661"]]
  ++ [("method owner refusal " ++ owner, refused
        (projectWord1632ArithmeticPlan wanted (method {msOwner = owner}) docHash sourceHash base))
      | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity refusal " ++ name, refused (projectWord1632ArithmeticPlan different method docHash sourceHash base))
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
    ,("INT mask type", refused (validatePlan (plan {pCode = map (\op -> if op == OLdcLong 65535 then OLdcInt 65535 else op) (pCode plan)})))
    ,("missing mask operand", refused (validatePlan (plan {pCode = filter (/= OLdcLong 65535) (pCode plan)})))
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
  let checks = positiveChecks ++ modelChecks ++ widthChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word1632ArithmeticCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
