-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source admission and physical-method model checks. Synthetic
-- documents deliberately omit the caller's full-document validation envelope;
-- they are neither frontend exports nor an independent native oracle.
-- The model interprets the emitted bank/locals/stack and JVM Int64 operations;
-- expected results independently use Integer modulo 256, 65536, or 2^32.
--
-- This slice admits plus/sub/times Word8#, Word16#, and Word32# with exactly one
-- same-width literal operand. Existing var-var lanes refuse literals, so
-- the two legs never double-admit.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-sized-word-arithmetic-literal, plan-model, jstg-reader,
-- jstg-lowerer, worker-encoder. Use the existing bounded resource/sandbox runner.
-- GHC compilation, fresh fixture capture and native/JAR execution are UNRUN.
module Main (main) where

import Data.Bits ((.&.))
import Data.Int (Int64)
import SizedWordArithmeticLiteral (projectSizedWordArithmeticLiteralPlan)
import qualified Word8Arithmetic as Binary (projectWord8ArithmeticPlan)
import qualified Word1632Arithmetic as Binary1632 (projectWord1632ArithmeticPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

wantedFor :: String -> WantedWorker
wantedFor name = WantedWorker "main" "Main" name "v"

wanted :: WantedWorker
wanted = wantedFor "rawPlusWord8Lit"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj [("entity", JStr "binding"), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

first, global :: JVal
first = local "x" "0"
global = globalFor "rawPlusWord8Lit"

globalFor :: String -> JVal
globalFor name = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr name), ("ns", JStr "v"), ("unit", JStr "main")]

-- | The three admitted literal ops with their physical op and independent
-- Integer oracle, applied in source operand order: the literal-first
-- subtraction documents compute literal-minus-formal.
data LitOp = LitOp
  { litPrimop :: String
  , litWorker :: String
  , litPhysical :: Op
  , litOracle :: Integer -> Integer -> Integer
  }

plusOp, subOp, timesOp :: LitOp
plusOp = LitOp "plusWord8#" "rawPlusWord8Lit" OLAdd (+)
subOp = LitOp "subWord8#" "rawSubWord8Lit" OLSub (-)
timesOp = LitOp "timesWord8#" "rawTimesWord8Lit" OLMul (*)

litOps :: [LitOp]
litOps = [plusOp, subOp, timesOp]

var, arg :: JVal -> JVal
var ident = JObj [("var", ident)]
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word8"])]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word8"), ("value", JStr digits)])]

entry :: String -> [JVal] -> JVal
entry = entryFor "rawPlusWord8Lit"

entryFor :: String -> String -> [JVal] -> JVal
entryFor name operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalFor name), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op"),
       ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
       ("result_reps", JArr [JStr "word8"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
     ("type_reps", JArr [JStr "word8"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document = documentFor "rawPlusWord8Lit"

documentFor :: String -> String -> [JVal] -> JVal
documentFor name operation operands = JObj [("bindings", JArr [entryFor name operation operands])]

base :: JVal
base = document "plusWord8#" [var first, lit "1"]

-- | Synthetic document for one admitted op/worker with the literal in the
-- stated source position (literalFirst mirrors literal-minus-formal for
-- the non-commutative subtraction).
litDoc :: LitOp -> Bool -> Integer -> JVal
litDoc lop literalFirst number
  | literalFirst = documentFor (litWorker lop) (litPrimop lop) [lit (show number), var first]
  | otherwise = documentFor (litWorker lop) (litPrimop lop) [var first, lit (show number)]

-- | Independent oracle applied in source operand order, then wrapped.
litExpected :: LitOp -> Bool -> Int64 -> Integer -> Int64
litExpected lop literalFirst input number = unsigned8 raw
  where
    raw
      | literalFirst = litOracle lop number (toInteger input)
      | otherwise = litOracle lop (toInteger input) number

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
literalPath :: [Step]
literalPath = bodyPath ++ [Key "args", Index 1, Key "lit"]

project :: JVal -> Either String Plan
project = projectFor "rawPlusWord8Lit"

projectFor :: String -> JVal -> Either String Plan
projectFor name = projectSizedWordArithmeticLiteralPlan (wantedFor name) method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted = acceptedFor "rawPlusWord8Lit"

acceptedFor :: String -> JVal -> (Plan -> Bool) -> Bool
acceptedFor name doc predicate = case projectFor name doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

-- Boundary pool: zero, one, small values, the signed-byte edges 7f/80 and
-- the top wrap edges fd/fe/ff. Both operand positions are admitted.
literalEdges :: [Integer]
literalEdges = [0, 1, 2, 3, 7, 127, 128, 253, 254, 255]

expectedCode :: Op -> [Op] -> [Op]
expectedCode = expectedCodeWithMask 255

expectedCodeWithMask :: Integer -> Op -> [Op] -> [Op]
expectedCodeWithMask mask physical loads =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ]
  ++ loads ++ [physical, OLdcLong mask, OLAnd, OLStore 4]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("literal physical " ++ litPrimop lop ++ " " ++ show number ++ " position " ++ side,
      acceptedFor (litWorker lop) (litDoc lop literalFirst number)
        (\plan -> pCode plan == expectedCode (litPhysical lop) loads
          && length (pCode plan) == 19 && roundTrip plan))
  | lop <- litOps
  , number <- literalEdges
  , (side, literalFirst, loads) <-
      [ ("var-first", False, [OLLoad 2, OLdcLong number])
      , ("literal-first", True, [OLdcLong number, OLLoad 2]) ]]
  ++ [("fixed slots and ABI", accepted base (\plan -> pReserved plan == exactReserved
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]))
     ,("bound worker/method/hashes/v1.1", accepted base (\plan ->
        pWorker plan == WorkerIdent "main" "Main" "rawPlusWord8Lit" "v"
        && pMethod plan == MethodRef "hs/main/Main" "b7"
        && pDocHash plan == docHash && pSrcHash plan == sourceHash
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11))
     ,("bound sub/times workers and methods",
        all (\(name, primop) -> acceptedFor name (documentFor name primop [var first, lit "1"]) (\plan ->
          pWorker plan == WorkerIdent "main" "Main" name "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11))
        [("rawSubWord8Lit", "subWord8#"), ("rawTimesWord8Lit", "timesWord8#")])
     ,("consistent local rename", accepted (changeFirst "name" (JStr "renamed")) roundTrip)
     ,("max local ordinal full matching", accepted (changeFirst "ord" (JNum "2147483647")) roundTrip)
     ,("top canonical ordinal", accepted
        (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ,("bind-group top selection", accepted (JObj [("bindings", JArr
        [JObj [("kind", JStr "bind"), ("rec", JBool False),
          ("binds", JArr [entry "plusWord8#" [var first, lit "1"]])]])]) roundTrip)
     ,("object order irrelevant", accepted (reverseObjects base) roundTrip)
     ,("existing uppercase hex contract", case projectSizedWordArithmeticLiteralPlan wanted method
          (replicate 64 'A') (replicate 64 'B') base of
            Left _ -> False
            Right plan -> roundTrip plan)]
  where
    changeFirst key value = alter (formalPath ++ [Key "id"]) (put key value)
      (alter (operandPath ++ [Key "var"]) (put key value) base)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Physical model: JVM long arithmetic wraps at 64 bits, then LONG bitwise
-- AND zero-extends the result to [0,255]. Bank1 must remain unchanged.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan input literal = go (pCode plan) [] [] (input, literal)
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

unsigned8 :: Integer -> Int64
unsigned8 number = fromInteger (number `mod` 256)

modelInputs :: [Int64]
modelInputs = [0, 1, 2, 3, 7, 63, 64, 127, 128, 129, 254, 255]

-- | Explicit byte-wrap edges per op and source position: the
-- subtraction edges cover 0-1 and 0-255 borrows in both orders, and the
-- multiplication edges cover 255*255, 16*16 and 0*255.
wrapEdges :: [(LitOp, Bool, String, Int64, Integer, Integer)]
wrapEdges =
  [ (plusOp, False, "var-first", 255, 1, 0), (plusOp, False, "var-first", 0, 255, 255)
  , (plusOp, False, "var-first", 255, 255, 254), (plusOp, False, "var-first", 128, 128, 0)
  , (plusOp, False, "var-first", 7, 2, 9), (plusOp, False, "var-first", 2, 7, 9)
  , (plusOp, False, "var-first", 0, 0, 0), (plusOp, False, "var-first", 254, 2, 0)
  , (subOp, False, "var-first", 0, 1, 255), (subOp, False, "var-first", 0, 255, 1)
  , (subOp, False, "var-first", 5, 5, 0), (subOp, False, "var-first", 255, 255, 0)
  , (subOp, False, "var-first", 1, 0, 1), (subOp, False, "var-first", 0, 0, 0)
  , (subOp, True, "literal-first", 1, 0, 255), (subOp, True, "literal-first", 255, 0, 1)
  , (subOp, True, "literal-first", 0, 1, 1), (subOp, True, "literal-first", 5, 5, 0)
  , (timesOp, False, "var-first", 255, 255, 1), (timesOp, False, "var-first", 16, 16, 0)
  , (timesOp, False, "var-first", 0, 255, 0), (timesOp, False, "var-first", 255, 1, 255)
  , (timesOp, False, "var-first", 0, 0, 0), (timesOp, False, "var-first", 128, 2, 0)
  , (timesOp, True, "literal-first", 255, 255, 1), (timesOp, True, "literal-first", 16, 16, 0)
  , (timesOp, True, "literal-first", 0, 255, 0), (timesOp, True, "literal-first", 3, 85, 255)
  ]

modelChecks :: [(String, Bool)]
modelChecks =
  [("Integer modulo256 vs physical literal " ++ litPrimop lop ++ " " ++ show number
      ++ " " ++ side ++ " input " ++ show input,
      acceptedFor (litWorker lop) (litDoc lop literalFirst number) (\plan ->
        runPlan plan input (fromInteger number)
          == Right (litExpected lop literalFirst input number, fromInteger number)))
  | lop <- litOps
  , number <- literalEdges, input <- modelInputs
  , (side, literalFirst) <- [("var-first", False), ("literal-first", True)]]
  ++ [("explicit wrap edge " ++ litPrimop lop ++ " " ++ side ++ " " ++ show (input, number, expected),
        acceptedFor (litWorker lop) (litDoc lop literalFirst number) (\plan ->
          runPlan plan input (fromInteger number) == Right (fromInteger expected, fromInteger number)))
      | (lop, literalFirst, side, input, number, expected) <- wrapEdges]
  ++ [("model detects removed mask", accepted base (\plan ->
        runPlan (plan {pCode = filter (`notElem` [OLdcLong 255, OLAnd]) (pCode plan)}) 255 1
          == Right (256, 1)))
     ,("model detects seven-bit mask", accepted base (\plan ->
        runPlan (plan {pCode = map (\op -> if op == OLdcLong 255 then OLdcLong 127 else op) (pCode plan)}) 128 0
          == Right (0, 0)))
     ,("model detects literal substitution", accepted base (\plan ->
        runPlan (plan {pCode = map (\op -> if op == OLdcLong 1 then OLdcLong 2 else op) (pCode plan)}) 0 1
          == Right (2, 1)))]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [("wrong op plusWord#", document "plusWord#" [var first, lit "1"])
  ,("wrong op narrow8Word#", document "narrow8Word#" [var first, lit "1"])
  ,("both-var refuses", document "plusWord8#" [var first, var first])
  ,("both-literal refuses", document "plusWord8#" [lit "0", lit "1"])
  ,("sub both-var refuses", document "subWord8#" [var first, var first])
  ,("sub both-literal refuses", document "subWord8#" [lit "0", lit "1"])
  ,("times both-var refuses", document "timesWord8#" [var first, var first])
  ,("times both-literal refuses", document "timesWord8#" [lit "0", lit "1"])
  ,("literal-first wrong op", document "minusWord#" [lit "1", var first])
  ,("literal operand", document "plusWord8#" [var first, lit "256"])
  ,("negative literal", document "plusWord8#" [var first, lit "-1"])
  ,("noncanonical zero literal", document "plusWord8#" [var first, lit "-0"])
  ,("leading-zero literal", document "plusWord8#" [var first, lit "01"])
  ,("double-zero literal", document "plusWord8#" [var first, lit "00"])
  ,("signed literal", document "plusWord8#" [var first, lit "+1"])
  ,("spaced literal", document "plusWord8#" [var first, lit " 1"])
  ,("trailing-space literal", document "plusWord8#" [var first, lit "1 "])
  ,("decimal literal", document "plusWord8#" [var first, lit "1.0"])
  ,("empty literal", document "plusWord8#" [var first, lit ""])
  ,("out-of-range literal", document "plusWord8#" [var first, lit "1000"])
  ,("far out-of-range literal", document "plusWord8#" [var first, lit "99999999999999999999"])
  ,("wrong literal type int", alter literalPath (put "type" (JStr "int")) base)
  ,("wrong literal type word", alter literalPath (put "type" (JStr "word")) base)
  ,("wrong literal type int8", alter literalPath (put "type" (JStr "int8")) base)
  ,("wrong literal tag", alter literalPath (put "l" (JStr "char")) base)
  ,("literal missing value", alter literalPath (dropKey "value") base)
  ,("literal extra key", alter literalPath (put "extra" (JBool True)) base)
  ,("literal duplicate value", alter literalPath (duplicate "value" (JStr "2")) base)
  ,("literal numeric JSON value", alter literalPath (put "value" (JNum "1")) base)
  ,("operand has var and lit", alter operandPath (put "lit" (JObj [])) base)
  ,("two formals still refuse", alter rhsPath (put "args" (JArr [arg first, arg (local "y" "1")])) base)
  ,("zero formals", alter rhsPath (put "args" (JArr [])) base)
  ,("operand changed ord", alter (operandPath ++ [Key "var"]) (put "ord" (JNum "1")) base)
  ,("capture", alter rhsPath (put "free" (JArr [first])) base)
  ,("missing free", alter rhsPath (dropKey "free") base)
  ,("nonclosure", alter rhsPath (put "kind" (JStr "con")) base)
  ,("wrong operation kind", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  ,("missing op name", alter (bodyPath ++ [Key "op"]) (dropKey "name") base)
  ,("malformed document", JArr [])
  ,("missing bindings", JObj [])
  ,("empty bindings", JObj [("bindings", JArr [])])
  ,("ambiguous worker", JObj [("bindings", JArr
      [entry "plusWord8#" [var first, lit "1"], entry "plusWord8#" [lit "2", var first]])])
  ,("operand extra field", alter operandPath (put "extra" (JBool True)) base)
  ,("operand duplicate var", alter operandPath (duplicate "var" first) base)]
  ++ [("missing required " ++ name, alter path (dropKey name) base)
      | (path, names) <- [(bindingPath, ["binder", "rhs"]), (rhsPath, ["args", "body", "kind", "type_reps", "update"]),
          (bodyPath, ["args", "e", "op", "result_reps"]), (formalPath, ["id", "reps"])]
      , name <- names]
  ++ [("duplicate shape " ++ show path, alter path (duplicate key value) base)
      | (path, key, value) <- [([], "bindings", JArr []), (bindingPath, "rhs", JObj []),
          (rhsPath, "body", JObj []), (bodyPath, "e", JStr "op"), (formalPath, "id", first),
          (formalPath ++ [Key "id"], "name", JStr "x"), (bodyPath ++ [Key "op"], "name", JStr "plusWord8#")]]
  ++ [("wrong identity " ++ show path ++ " " ++ key, alter path (put key value) base)
      | path <- [bindingPath ++ [Key "binder", Key "id"], formalPath ++ [Key "id"], operandPath ++ [Key "var"]]
      , (key, value) <- [("name", JStr "different"), ("ns", JStr "f"), ("entity", JStr "data-con"),
          ("parent", JStr "P"), ("unit", JStr "other"), ("module", JStr "Other")]]
  ++ [("consistent invalid local ordinal " ++ ordinal,
        alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum ordinal)) base))
      | ordinal <- ["-1", "01", "1.0", "2147483648", "", "\x0661"]]
  ++ [("missing local identity " ++ name, alter (formalPath ++ [Key "id"]) (dropKey name) base)
      | name <- ["ord", "entity", "name", "ns"]]
  ++ [("wrong reps " ++ show path ++ " " ++ rep, alter path (put name (JArr [JStr rep])) base)
      | (path, name) <- [(formalPath, "reps"), (rhsPath, "type_reps"), (bodyPath, "result_reps")]
      , rep <- ["int", "word", "int8", "word16", "word64", "float", "lifted", "void"]]
  ++ [("wrong top reps", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word8"])) base)
     ,("empty rep list", alter formalPath (put "reps" (JArr [])) base)
     ,("multi rep list", alter bodyPath (put "result_reps" (JArr [JStr "word8", JStr "word8"])) base)]
  ++ [("wrong update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("nested body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "lit", "tick"]]
  ++ [("different primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["plusWord#", "minusWord#", "timesWord#", "plusInt8#", "subInt8#", "timesInt8#", "plusWord64#",
          "narrow8Word#", "wordToWord8#", "notWord8#", "plusWord8", "uncheckedShiftLWord8#", "quotWord8#"]]
  ++ [("formal arity " ++ show (length args), alter rhsPath (put "args" (JArr args)) base)
      | args <- [[], [arg first, arg (local "y" "1")]]]
  ++ [("operand arity " ++ show (length args), alter bodyPath (put "args" (JArr args)) base)
      | args <- [[], [var first], [var first, lit "1", var first]]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("fixed bank refusal " ++ show x, refused
      (projectSizedWordArithmeticLiteralPlan wanted (method {msBankX = x}) docHash sourceHash base))
  | x <- [-1, 1, 2]]
  ++ [("hash refusal " ++ show hash, refused (projectSizedWordArithmeticLiteralPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("source hash refusal", refused (projectSizedWordArithmeticLiteralPlan wanted method docHash "bad" base))]
  ++ [("method name refusal " ++ name, refused
        (projectSizedWordArithmeticLiteralPlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["", "b", "b-1", "b+1", "entry", "b\x0661"]]
  ++ [("method owner refusal " ++ owner, refused
        (projectSizedWordArithmeticLiteralPlan wanted (method {msOwner = owner}) docHash sourceHash base))
      | owner <- ["", "java/lang/Object", "hs/", "hs/main.Main"]]
  ++ [("wanted full identity refusal " ++ name, refused (projectSizedWordArithmeticLiteralPlan different method docHash sourceHash base))
      | (name, different) <- [("unit", wanted {wwUnit = "other"}), ("module", wanted {wwModule = "Other"}),
          ("name", wanted {wwName = "other"}), ("ns", wanted {wwNs = "f"})]]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [("overlapping long slots", refused (validatePlan (plan {pSlots =
        [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    ,("upper TOP load", refused (validatePlan (plan {pCode = map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
    ,("uninitialized result", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    ,("INT mask type", refused (validatePlan (plan {pCode = map (\op -> if op == OLdcLong 255 then OLdcInt 255 else op) (pCode plan)})))
    ,("missing mask operand", refused (validatePlan (plan {pCode = filter (/= OLdcLong 255) (pCode plan)})))
    ,("old gate cannot admit land", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = planGate}})))
    ,("old raw gate cannot decode land", refused (parseJson (encodePlan (plan {pAdmission =
        (pAdmission plan) {aGate = planGate}})) >>= decodePlan))
    ,("return code malformed", case reverse (pCode plan) of
       [] -> False -- Unexpected empty code must fail this control.
       _ : prefix -> refused (validatePlan (plan {pCode = reverse prefix ++ [OLdcInt 0, OIReturn]})))
    ,("instruction cap", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ,("slot cap", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    ]

-- The v1.1 gate carries the land/lor/lxor vocabulary; v1.2 retains every
-- old op. Raw decode stays structural, so typed validation is the refusal
-- point for older gates carrying newer ops.
gateChecks :: [(String, Bool)]
gateChecks = case project base of
  Left _ -> [("gate prerequisites", False)]
  Right plan ->
    let withGate gate = plan {pAdmission = (pAdmission plan) {aGate = gate}}
        decode = parseJson . encodePlan
    in [("v1.1 explicit gate", aGate (pAdmission plan) == planGateV11 && roundTrip plan)
       ,("v1 typed refusal", refused (validatePlan (withGate planGate)))
       ,("v1 raw unknown op", (decode (withGate planGate) >>= decodePlan) == Left "unknown op: land")
       ,("v1.2 old ops retained", validatePlan (withGate planGateV12) == Right ())
       ,("future typed refusal", refused (validatePlan (withGate "native-plan-v2")))
       ,("future raw unknown op", (decode (withGate "native-plan-v2") >>= decodePlan) == Left "unknown op: land")
       ,("old admission emitter remains v1", emitAdmission worker docHash sourceHash
          == Right (Admission worker docHash sourceHash planGate))
       ]
  where
    worker = WorkerIdent "main" "Main" "rawPlusWord8Lit" "v"

-- The var-var lane and this literal lane are disjoint: each refuses the
-- other's positive shape, so no document double-admits.
disjointChecks :: [(String, Bool)]
disjointChecks =
  [("binary var-var lane refuses literal body",
      refused (Binary.projectWord8ArithmeticPlan wanted method docHash sourceHash base))
  ,("binary var-var lane refuses sub literal body",
      refused (Binary.projectWord8ArithmeticPlan (wantedFor "rawSubWord8Lit") method docHash sourceHash
        (documentFor "rawSubWord8Lit" "subWord8#" [var first, lit "1"])))
  ,("binary var-var lane refuses times literal body",
      refused (Binary.projectWord8ArithmeticPlan (wantedFor "rawTimesWord8Lit") method docHash sourceHash
        (documentFor "rawTimesWord8Lit" "timesWord8#" [var first, lit "1"])))
  ,("literal lane refuses var-var body",
      refused (project (document "plusWord8#" [var first, var (local "y" "1")])))
  ,("literal lane refuses subWord8# var-var body",
      refused (project (document "subWord8#" [var first, var (local "y" "1")])))
  ,("literal lane refuses timesWord8# var-var body",
      refused (project (document "timesWord8#" [var first, var (local "y" "1")])))
  ,("literal lane refuses subWord8# both-literal body",
      refused (project (document "subWord8#" [lit "0", lit "1"])))
  ,("literal lane refuses timesWord8# both-literal body",
      refused (project (document "timesWord8#" [lit "0", lit "1"])))]

-- Word16/Word32 v1.1 coverage reuses the original Word8 suite unchanged.
-- Independent Integer modulo-width oracles check the emitted mask and the
-- single-formal fixed ABI for every operation and operand order.
wordSizedLit :: String -> String -> JVal
wordSizedLit rep digits = JObj [("lit", JObj [("l", JStr "number"),
  ("type", JStr rep), ("value", JStr digits)])]

wordSizedDoc :: String -> String -> String -> Bool -> Integer -> JVal
wordSizedDoc rep name operation literalFirst number = JObj [("bindings", JArr [entry])]
  where
    literal = wordSizedLit rep (show number)
    operands = if literalFirst then [literal, var first] else [var first, literal]
    entry = JObj [("binder", JObj [("exported", JBool True), ("id", globalFor name),
       ("reps", JArr [JStr "lifted"])]),
      ("rhs", JObj [("args", JArr [JObj [("id", first), ("reps", JArr [JStr rep])]),
       ("body", JObj [("e", JStr "op"),
        ("op", JObj [("k", JStr "primop"), ("name", JStr operation)]),
        ("args", JArr operands), ("result_reps", JArr [JStr rep])]),
       ("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure"),
       ("type_reps", JArr [JStr rep]), ("update", JStr "reentrant")])]

word16Doc :: String -> String -> Bool -> Integer -> JVal
word16Doc = wordSizedDoc "word16"

word32Doc :: String -> String -> Bool -> Integer -> JVal
word32Doc = wordSizedDoc "word32"

word16VarVarDoc :: String -> String -> JVal
word16VarVarDoc name operation =
  alter (rhsPath ++ [Key "args"]) (const (JArr
      [JObj [("id", first), ("reps", JArr [JStr "word16"])]
      ,JObj [("id", second), ("reps", JArr [JStr "word16"])]]))
    (alter (bodyPath ++ [Key "args"]) (const (JArr [var first, var second]))
      (word16Doc name operation False 1))
  where
    second = local "y" "1"

word32VarVarDoc :: String -> String -> JVal
word32VarVarDoc name operation =
  alter (rhsPath ++ [Key "args"]) (const (JArr
      [JObj [("id", first), ("reps", JArr [JStr "word32"])]
      ,JObj [("id", second), ("reps", JArr [JStr "word32"])]]))
    (alter (bodyPath ++ [Key "args"]) (const (JArr [var first, var second]))
      (word32Doc name operation False 1))
  where
    second = local "y" "1"

word16PositiveChecks :: [(String, Bool)]
word16PositiveChecks =
  [("Word16 " ++ operation ++ " literal " ++ show number ++ " position=" ++ show literalFirst,
    case projectSizedWordArithmeticLiteralPlan (wantedFor name) method docHash sourceHash
        (word16Doc name operation literalFirst number) of
      Left _ -> False
      Right plan ->
        let loads = if literalFirst then [OLdcLong number, OLLoad 2]
                    else [OLLoad 2, OLdcLong number]
            expectedCode16 = expectedCodeWithMask 65535 physical loads
            raw = case (physical, literalFirst) of
              (OLAdd, _) -> toInteger input + number
              (OLSub, False) -> toInteger input - number
              (OLSub, True) -> number - toInteger input
              (OLMul, _) -> toInteger input * number
              _ -> 0
        in validatePlan plan == Right () && roundTrip plan
                      && pWorker plan == WorkerIdent "main" "Main" name "v"
                      && pMethod plan == MethodRef "hs/main/Main" "b7"
                      && pDocHash plan == docHash && pSrcHash plan == sourceHash
                      && pReserved plan == exactReserved
                      && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
                      && pAdmission plan == Admission (WorkerIdent "main" "Main" name "v")
                           docHash sourceHash planGateV11
                      && pCode plan == expectedCode16 && length (pCode plan) == 19
                      && runPlan plan input (fromInteger number)
                           == Right (fromInteger (raw `mod` 65536), fromInteger number))
  | (name, operation, physical) <-
      [("rawPlusWord16Lit", "plusWord16#", OLAdd),
       ("rawSubWord16Lit", "subWord16#", OLSub),
       ("rawTimesWord16Lit", "timesWord16#", OLMul)]
  , number <- [0, 1, 32767, 32768, 65534, 65535]
  , input <- [0, 1, 32767, 32768, 65534, 65535]
  , literalFirst <- [False, True]]
  ++ [("Word16 rejects boundary and cross-width case " ++ show (operation, literal),
      refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord16Lit") method docHash sourceHash
        (word16Doc "rawPlusWord16Lit" operation False literal)))
      | (operation, literal) <- [("plusWord16#", 65536), ("plusWord8#", 1),
                                  ("subWord8#", 1), ("timesWord8#", 1)]]
  ++ [("Word16 rejects mismatched formal/result rep " ++ rep,
      refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord16Lit") method docHash sourceHash
        (alter (formalPath ++ [Key "reps"]) (const (JArr [JStr rep]))
          (word16Doc "rawPlusWord16Lit" "plusWord16#" False 1))))
      | rep <- ["word8", "int16", "word"]]
  ++ [("Word16 rejects noncanonical literal spelling",
      refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord16Lit") method docHash sourceHash
        (alter ([Key "bindings", Index 0, Key "rhs", Key "body", Key "args", Index 1, Key "lit"])
          (put "value" (JStr "01")) (word16Doc "rawPlusWord16Lit" "plusWord16#" False 1))))]
  ++ [("Word16 var-var lane refuses literal body",
        refused (Binary1632.projectWord1632ArithmeticPlan (wantedFor "rawPlusWord16Lit")
          method docHash sourceHash (word16Doc "rawPlusWord16Lit" "plusWord16#" False 1)))
     ,("Word16 literal lane refuses var-var body",
        refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord16Lit") method docHash sourceHash
          (word16VarVarDoc "rawPlusWord16Lit" "plusWord16#"))) ]

word32PositiveChecks :: [(String, Bool)]
word32PositiveChecks =
  [("Word32 " ++ operation ++ " literal " ++ show number ++ " position=" ++ show literalFirst,
    case projectSizedWordArithmeticLiteralPlan (wantedFor name) method docHash sourceHash
        (word32Doc name operation literalFirst number) of
      Left _ -> False
      Right plan ->
        let loads = if literalFirst then [OLdcLong number, OLLoad 2]
                    else [OLLoad 2, OLdcLong number]
            expectedCode32 = expectedCodeWithMask 4294967295 physical loads
            raw = case (physical, literalFirst) of
              (OLAdd, _) -> toInteger input + number
              (OLSub, False) -> toInteger input - number
              (OLSub, True) -> number - toInteger input
              (OLMul, _) -> toInteger input * number
              _ -> 0
        in validatePlan plan == Right () && roundTrip plan
            && pWorker plan == WorkerIdent "main" "Main" name "v"
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && pDocHash plan == docHash && pSrcHash plan == sourceHash
            && pReserved plan == exactReserved
            && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
            && pAdmission plan == Admission (WorkerIdent "main" "Main" name "v")
                 docHash sourceHash planGateV11
            && pCode plan == expectedCode32 && length (pCode plan) == 19
            && runPlan plan input (fromInteger number)
                 == Right (fromInteger (raw `mod` 4294967296), fromInteger number))
  | (name, operation, physical) <-
      [("rawPlusWord32Lit", "plusWord32#", OLAdd),
       ("rawSubWord32Lit", "subWord32#", OLSub),
       ("rawTimesWord32Lit", "timesWord32#", OLMul)]
  , number <- [0, 1, 2147483647, 2147483648, 4294967294, 4294967295]
  , input <- [0, 1, 2147483647, 2147483648, 4294967294, 4294967295]
  , literalFirst <- [False, True]]
  ++ [("Word32 rejects boundary/cross-width " ++ show (operation, literal),
      refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord32Lit") method docHash sourceHash
        (word32Doc "rawPlusWord32Lit" operation False literal)))
      | (operation, literal) <- [("plusWord32#", 4294967296), ("plusWord16#", 1),
                                  ("subWord16#", 1), ("timesWord16#", 1)]]
  ++ [("Word32 rejects mismatched rep " ++ rep,
      refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord32Lit") method docHash sourceHash
        (alter path (const (JArr [JStr rep]))
          (word32Doc "rawPlusWord32Lit" "plusWord32#" False 1))))
      | (path, rep) <- [(formalPath ++ [Key "reps"], "word16"),
                        (rhsPath ++ [Key "type_reps"], "word16"),
                        (bodyPath ++ [Key "result_reps"], "word16")]]
  ++ [("Word32 rejects noncanonical literal spelling",
      refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord32Lit") method docHash sourceHash
        (alter ([Key "bindings", Index 0, Key "rhs", Key "body", Key "args", Index 1, Key "lit"])
          (put "value" (JStr "01")) (word32Doc "rawPlusWord32Lit" "plusWord32#" False 1))))]
  ++ [("Word32 var-var lane refuses literal body",
        refused (Binary1632.projectWord1632ArithmeticPlan (wantedFor "rawPlusWord32Lit")
          method docHash sourceHash (word32Doc "rawPlusWord32Lit" "plusWord32#" False 1)))
     ,("Word32 literal lane refuses var-var body",
        refused (projectSizedWordArithmeticLiteralPlan (wantedFor "rawPlusWord32Lit") method docHash sourceHash
          (word32VarVarDoc "rawPlusWord32Lit" "plusWord32#"))) ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ modelChecks ++ word16PositiveChecks ++ word32PositiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ gateChecks ++ disjointChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("SizedWordArithmeticLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
