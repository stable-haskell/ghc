-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source admission and physical-method model checks. Synthetic
-- documents deliberately omit the caller's full-document validation envelope;
-- they are neither frontend exports nor an independent native oracle.
-- The model interprets the emitted bank/locals/stack and JVM LONG bitwise
-- operations; expected bits independently use per-bit Integer arithmetic.
-- Bitwise AND/OR/XOR of in-range operands stays in range, so the emitted
-- method carries no narrowing mask and none is modelled.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-sized-word-bit, plan-model, jstg-reader, jstg-lowerer,
-- worker-encoder. Use the existing bounded resource/sandbox runner.
-- GHC compilation, fresh fixture capture and native/JAR execution are UNRUN.
module Main (main) where

import Data.Bits ((.&.), (.|.), xor)
import Data.Word (Word64)
import SizedWordBit (projectSizedWordBitPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawAndWord8" "v"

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
  ("name", JStr "rawAndWord8"), ("ns", JStr "v"), ("unit", JStr "main")]

data Width = W8 | W16 | W32
  deriving (Eq, Show)

sourceRep :: Width -> String
sourceRep W8 = "word8"
sourceRep W16 = "word16"
sourceRep W32 = "word32"

modulus :: Width -> Integer
modulus W8 = 256
modulus W16 = 65536
modulus W32 = 4294967296

other :: Width -> Width
other W8 = W16
other W16 = W32
other W32 = W8

var :: JVal -> JVal
var ident = JObj [("var", ident)]

argFor :: Width -> JVal -> JVal
argFor width ident = JObj [("id", ident), ("reps", JArr [JStr (sourceRep width)])]

entryFor :: Width -> String -> [JVal] -> JVal
entryFor width operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argFor width first, argFor width second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op"),
       ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr (sourceRep width)])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr (sourceRep width)]), ("update", JStr "reentrant")])]

documentFor :: Width -> String -> [JVal] -> JVal
documentFor width operation operands = JObj [("bindings", JArr [entryFor width operation operands])]

base :: JVal
base = documentFor W8 "andWord8#" [var first, var second]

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
project = projectSizedWordBitPlan wanted method docHash sourceHash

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

-- Truth relations select the table row; the physical op below is fixed
-- per row and never supplied by caller input.
operations :: [(Width, String, Op, Bool -> Bool -> Bool)]
operations =
  [(W8, "andWord8#", OLAnd, (&&)), (W8, "orWord8#", OLOr, (||)), (W8, "xorWord8#", OLXor, (/=)),
   (W16, "andWord16#", OLAnd, (&&)), (W16, "orWord16#", OLOr, (||)), (W16, "xorWord16#", OLXor, (/=)),
   (W32, "andWord32#", OLAnd, (&&)), (W32, "orWord32#", OLOr, (||)), (W32, "xorWord32#", OLXor, (/=))]

expectedCode :: Op -> [Op]
expectedCode operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLLoad 4, operation, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical bit " ++ name, accepted (documentFor width name [var first, var second])
      (\plan -> pCode plan == expectedCode operation && length (pCode plan) == 22 && roundTrip plan))
  | (width, name, operation, _) <- operations]
  ++ [("fixed slots and ABI", accepted base (\plan -> pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]))
     ,("bound worker/method/hashes/v1.1", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawAndWord8" "v"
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
          ("binds", JArr [entryFor W8 "andWord8#" [var first, var second]])]])]) roundTrip)
     ,("object order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("existing uppercase hex contract", case projectSizedWordBitPlan wanted method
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

-- An independent small physical-op interpreter exercises the emitted bank
-- and local traffic. Bitwise operations use Word64 Data.Bits; expectations
-- below use per-bit Integer arithmetic, not a stored Haskell/JVM stdout oracle.
data Value = FiberValue | BankValue | Small Integer | Wide Word64
  deriving (Eq, Show)

runPlan :: Plan -> Word64 -> Word64 -> Either String (Word64, Word64)
runPlan plan left right = go (pCode plan) [] [] (left, right)
  where
    go :: [Op] -> [Value] -> [(Int, Word64)] -> (Word64, Word64) -> Either String (Word64, Word64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLALoad : ops) (Small 1 : BankValue : stack) locals bank = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLAnd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l .&. r) : stack) locals bank
    go (OLOr : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l .|. r) : stack) locals bank
    go (OLXor : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l `xor` r) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, otherBank) =
      go ops stack locals (n, otherBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

-- No bitwise operation in this reference: decompose unsigned Integers by
-- division/parity, combine truth bits, and sum their place values.
referenceBits :: (Bool -> Bool -> Bool) -> Integer -> Integer -> Integer
referenceBits relation x y =
  let bitAt number bit = odd (number `div` (2 ^ bit))
  in sum [2 ^ bit | bit <- [0 .. 63 :: Int], relation (bitAt x bit) (bitAt y bit)]

modelInputs :: Width -> [Word64]
modelInputs width = map fromInteger [0, 1, 2, 3, half - 1, half, top - 1, top]
  where
    half = modulus width `div` 2
    top = modulus width - 1

modelChecks :: [(String, Bool)]
modelChecks =
  [("bit model " ++ name ++ " inputs " ++ show (left, right),
      accepted (documentFor width name [var first, var second]) (\plan ->
        pCode plan == expectedCode physical
          && runPlan plan left right == Right (fromInteger (referenceBits relation (toInteger left) (toInteger right)), right)))
  | (width, name, physical, relation) <- operations, left <- modelInputs width, right <- modelInputs width]
  ++ [("explicit all-ones edge " ++ name ++ " " ++ show (left, right),
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan plan left right == Right (expected, right)))
      | (width, name, left, right, expected) <-
          [(W8, "andWord8#", 255, 15, 15), (W8, "orWord8#", 240, 15, 255),
           (W8, "xorWord8#", 255, 255, 0), (W8, "xorWord8#", 170, 85, 255),
           (W16, "andWord16#", 65535, 4369, 4369), (W16, "orWord16#", 61440, 15, 61455),
           (W16, "xorWord16#", 65535, 65535, 0), (W16, "xorWord16#", 43690, 21845, 65535),
           (W32, "andWord32#", 4294967295, 252645135, 252645135),
           (W32, "orWord32#", 4042322160, 252645135, 4294967295),
           (W32, "xorWord32#", 4294967295, 4294967295, 0),
           (W32, "xorWord32#", 2863311530, 1431655765, 4294967295)]]
  ++ [("model detects changed opcode " ++ name,
        accepted (documentFor width name [var first, var second]) (\plan ->
          runPlan (plan {pCode = map flipOp (pCode plan)}) 12 10 /= Right (expected, 10)))
      | (width, name, expected) <-
          [(W8, "andWord8#", 8), (W16, "orWord16#", 14), (W32, "xorWord32#", 6)]]
  where
    -- Operand swaps are invisible to a commutative model, so mutate the
    -- opcode instead: AND/OR/XOR disagree on (12, 10), which is 8/14/6.
    flipOp OLAnd = OLOr
    flipOp OLOr = OLAnd
    flipOp OLXor = OLAnd
    flipOp operation = operation

-- Every operation must bind all four rep locations to its own table row.
-- Changing every rep consistently still cannot turn the original op into
-- another width or another family member; this is not an externally
-- chosen width or opcode.
widthChecks :: [(String, Bool)]
widthChecks =
  [("row-bound rep " ++ name ++ " " ++ show path ++ " " ++ rep,
      refused (project (alter path (put key (JArr [JStr rep])) (documentFor width name [var first, var second]))))
  | (width, name, _, _) <- operations
  , (path, key) <- [(formalPath, "reps"), (rhsPath ++ [Key "args", Index 1], "reps"),
      (rhsPath, "type_reps"), (bodyPath, "result_reps")]
  , rep <- ["int8", "int16", "int32", "word", "int", "word64", "float", "lifted", "void",
      sourceRep (other width)]]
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
    relabel rep = alter formalPath (put "reps" (JArr [JStr rep]))
      . alter (rhsPath ++ [Key "args", Index 1]) (put "reps" (JArr [JStr rep]))
      . alter rhsPath (put "type_reps" (JArr [JStr rep]))
      . alter bodyPath (put "result_reps" (JArr [JStr rep]))

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [("reversed ordered operands", documentFor W16 "andWord16#" [var second, var first])
  ,("repeated operand", documentFor W8 "orWord8#" [var first, var first])
  ,("literal operand", documentFor W32 "xorWord32#" [var first, JObj [("lit", JObj
      [("l", JStr "number"), ("type", JStr "word32"), ("value", JStr "1")])]])
  ,("duplicate formal", alter (rhsPath ++ [Key "args"]) (const (JArr [argFor W8 first, argFor W8 first]))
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
      [entryFor W8 "andWord8#" [var first, var second], entryFor W8 "orWord8#" [var first, var second]])])
  ,("ordinal ambiguity", JObj [("bindings", JArr [entryFor W8 "andWord8#" [var first, var second],
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entryFor W8 "andWord8#" [var first, var second])])])
  ,("operand extra field", alter operandPath (put "extra" (JBool True)) base)
  ,("operand duplicate var", alter operandPath (duplicate "var" first) base)]
  ++ [("missing required " ++ name, alter path (dropKey name) base)
      | (path, names) <- [(bindingPath, ["binder", "rhs"]), (rhsPath, ["args", "body", "kind", "type_reps", "update"]),
          (bodyPath, ["args", "e", "op", "result_reps"]), (formalPath, ["id", "reps"])]
      , name <- names]
  ++ [("duplicate shape " ++ show path, alter path (duplicate key value) base)
      | (path, key, value) <- [([], "bindings", JArr []), (bindingPath, "rhs", JObj []),
          (rhsPath, "body", JObj []), (bodyPath, "e", JStr "op"), (formalPath, "id", first),
          (formalPath ++ [Key "id"], "name", JStr "x"), (bodyPath ++ [Key "op"], "name", JStr "andWord8#")]]
  ++ [("wrong identity " ++ show path ++ " " ++ key, alter path (put key value) base)
      | path <- [bindingPath ++ [Key "binder", Key "id"], formalPath ++ [Key "id"], operandPath ++ [Key "var"]]
      , (key, value) <- [("name", JStr "different"), ("ns", JStr "f"), ("entity", JStr "data-con"),
          ("parent", JStr "P"), ("unit", JStr "other"), ("module", JStr "Other")]]
  ++ [("consistent invalid local ordinal " ++ ordinal,
        alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum ordinal)) base))
      | ordinal <- ["-1", "01", "1.0", "2147483648", ""]]
  ++ [("operand changed/dropped ord " ++ ordinal, alter (operandPath ++ [Key "var"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["1", "-1", "01", "1.0", "2147483648", ""]]
  ++ [("missing local identity " ++ name, alter (formalPath ++ [Key "id"]) (dropKey name) base)
      | name <- ["ord", "entity", "name", "ns"]]
  ++ [("missing operand identity " ++ name, alter (operandPath ++ [Key "var"]) (dropKey name) base)
      | name <- ["ord", "entity", "name", "ns"]]
  ++ [("noninteger local ordinal", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) base)
     ,("malformed top ordinal", alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "01")) base)]
  ++ [("wrong reps " ++ show path ++ " " ++ rep, alter path (put name (JArr [JStr rep])) base)
      | (path, name) <- [(formalPath, "reps"), (rhsPath ++ [Key "args", Index 1], "reps"),
          (rhsPath, "type_reps"), (bodyPath, "result_reps")]
      , rep <- ["int", "word", "int8", "word16", "word32", "word64", "float", "lifted", "void"]]
  ++ [("wrong top reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word8"])) base)
     ,("empty rep list", alter formalPath (put "reps" (JArr [])) base)
     ,("multi rep list", alter bodyPath (put "result_reps" (JArr [JStr "word8", JStr "word8"])) base)]
  ++ [("wrong update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("nested body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "lit", "tick"]]
  ++ [("different primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["plusWord8#", "notWord8#", "narrow8Word#", "wordToWord8#", "and#", "or#", "xor#",
          "plusWord16#", "notWord16#", "plusWord32#", "andWord8", "uncheckedShiftLWord8#",
          "andWord16#", "orWord32#"]]
  ++ [("formal arity " ++ show (length args), alter rhsPath (put "args" (JArr args)) base)
      | args <- [[], [argFor W8 first], [argFor W8 first, argFor W8 second, argFor W8 (local "z" "0")]]]
  ++ [("operand arity " ++ show (length args), alter bodyPath (put "args" (JArr args)) base)
      | args <- [[], [var first], [var first, var second, var first]]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed bank refusal " ++ show (x, y), refused
      (projectSizedWordBitPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2)]]
  ++ [("hash refusal " ++ show hash, refused (projectSizedWordBitPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectSizedWordBitPlan wanted method docHash "bad" base))]
  ++ [("method name refusal " ++ name, refused
        (projectSizedWordBitPlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["", "b", "b-1", "b+1", "entry"]]
  ++ [("method owner refusal " ++ owner, refused
        (projectSizedWordBitPlan wanted (method {msOwner = owner}) docHash sourceHash base))
      | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity refusal " ++ name, refused (projectSizedWordBitPlan different method docHash sourceHash base))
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
    then putStrLn ("SizedWordBitCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
