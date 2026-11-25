-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Word# constant-shift v1.2 source/physical-plan controls.
-- Synthetic models are not captured frontend output or a native oracle;
-- full original document validation/hash/actual target binding is caller-owned.
-- Fresh fixture direct-unary original-op capture and native/JAR are UNRUN.
-- Int64/Word64 physical shifts are checked by independent Integer arithmetic.
-- Provider c137601c supplies the frozen v1.2 definitions/typed policy.
-- These NEW focused Haskell controls and original fixture are still UNRUN.
-- Strict build: pinned GHC -Wall -Werror, base, existing module import paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Word (Word64)
import Data.Int (Int64)
import Data.List (isInfixOf)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntBit (projectIntBitPlan)
import IntChain (projectChainPlan)
import IntChainThree (projectChainThreePlan)
import IntNegate (projectNegatePlan)
import IntOrderCase (projectNeqCasePlan, projectOrderCasePlan)
import IntPredicate (projectPredicatePlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import Int64ToInt (projectInt64ToIntPlan)
import IntShiftLiteral (projectIntShiftLiteralPlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)
import WordBit (projectWordBitPlan)
import WordBitLiteral (projectWordBitLiteralPlan)
import WordCast (projectInt2WordPlan, projectWord2IntPlan)
import WordComplement (projectWordComplementPlan)
import WordLiteral (projectWordLiteralPlan)
import WordProject (projectWordPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanLower (emitAdmission)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawWordShiftL3" "v"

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
  ("name", JStr "rawWordShiftL3"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word"]) ]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "uncheckedShiftL#" [var first, lit "3"]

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
project = projectWordShiftLiteralPlan wanted method docHash sourceHash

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
-- unary bank0 input, cat-2 local intervals, result bank0 and explicit RETURN.
expectedCode :: [Op] -> Op -> [Op]
expectedCode loads operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ]
  ++ loads ++ [operation, OLStore 4]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

-- All64 legal counts exercise the exact adjacent INT-immediate plan shape.
counts :: [Integer]
counts = [0 .. 63]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [("physical " ++ name ++ " count " ++ show count,
    accepted (document name [var first, lit (show count)]) (\plan ->
      pCode plan == expectedCode [OLLoad 2, OLdcInt count] physical
        && length (pCode plan) == 17 && roundTrip plan))
  | (name, physical) <- operations, count <- counts]
  ++ [("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawWordShiftL3" "v"
          && pMethod plan == method
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12))
     ,("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False),
            ("binds", JArr [entry "uncheckedShiftL#" [var first, lit "3"]])]])]) roundTrip)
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
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "uncheckedShiftRL#" [var first, lit "1"], entry "uncheckedShiftL#" [lit "1", var first]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "uncheckedShiftRL#" [var first, lit "1"])]])])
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
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "uncheckedShiftL#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
  , ("two formals still refuse even with direct literal body", alter rhsPath (put "args" (JArr [arg first, arg second])) base)
  , ("both literals refuse", document "uncheckedShiftL#" [lit "0", lit "3"])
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
  , ("same-formal var/var refuses", document "uncheckedShiftRL#" [var first, var first])
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int8", "int32", "int64", "word64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int64", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int64", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["+#", "-#", "*#", "andI#", "orI#", "xorI#", "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#", "uncheckedShiftRA#",
          "uncheckedIShiftL64#", "uncheckedIShiftRA64#", "uncheckedIShiftRL64#", "int64ToInt#", "notI#", "negateInt#",
          "uncheckedShiftLInt8#", "uncheckedShiftRAInt8#", "uncheckedShiftRLInt8#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("noncanonical/out-of-range literal " ++ show digits, document "uncheckedShiftL#" [var first, lit digits])
      | digits <- ["", "-", "+", "-1", "-0", "+0", "+1", "00", "01", "003", "64", "99", "100", "128",
          "2147483647", "-2147483648", "9223372036854775807", "-9223372036854775808", " 3", "3 ", "3.0", "3e0",
          "\x0663", "\xFF13", "3\n", "\t0", replicate 100 '9']]
  ++ [("literal type " ++ rep, document "uncheckedShiftL#" [var first,
        alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
      | rep <- ["word", "int8", "int64", "word64", "float", "char"]]
  ++ [("literal structure " ++ label, document "uncheckedShiftL#" [var first, value])
      | (label, value) <-
          [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (lit "1"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "1"))
          ,("missing value", alter [Key "lit"] (dropKey "value") (lit "1"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (lit "1"))
          ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (lit "1"))
          ,("not object", JObj [("lit", JStr "1")])]]
  ++ [("swapped value/count", document "uncheckedShiftL#" [lit "3", var first])
     ,("undeclared dynamic count", document "uncheckedShiftRL#" [var first, var second])
     ,("count has var and lit", alter (bodyPath ++ [Key "args", Index 1]) (put "var" first) base)
     ,("count outer extra key", alter (bodyPath ++ [Key "args", Index 1]) (put "extra" (JBool True)) base)]

-- A synthetic two-formal app wrapper remains outside the unary direct gate.
-- This is a refusal model, not a claim about a captured compiler worker name.
twoArgWrapper :: JVal
twoArgWrapper = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawBitLitWrapper"))
  (alter rhsPath (put "args" (JArr [arg first, arg second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", global), ("args", JArr [var second])])) base))

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused
      (projectWordShiftLiteralPlan wanted (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "b1x"]]
  ++ [("bad owner " ++ show owner, refused
        (projectWordShiftLiteralPlan wanted (method {mOwner = owner}) docHash sourceHash base))
     | owner <- ["", "java/lang/Object", "hs/main.Main"]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectWordShiftLiteralPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectWordShiftLiteralPlan wanted method docHash "not-a-hash" base))
     ,("unknown namespace", refused (projectWordShiftLiteralPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectWordShiftLiteralPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ,("two-argument app wrapper refuses", refused
        (projectWordShiftLiteralPlan (wanted {wwName = "rawBitLitWrapper"}) method docHash sourceHash twoArgWrapper))]

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name | (name, _) <- operations]
  where
    checks name = case project (document name [var first, lit "3"]) of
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
        ]

-- A small independent physical-traffic interpreter: Int64 performs JVM
-- signed shifts; logical shift sees Word64 bits. Expected values below use
-- unbounded Integer multiplication/division, never this interpreter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan x y = go (pCode plan) [] [] (x, y)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLShl : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops (Wide (shiftL value (fromInteger count)) : stack) locals bank
    go (OLUShr : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops
          (Wide (fromIntegral (shiftR (fromIntegral value :: Word64) (fromInteger count))) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, yBank) = go ops stack locals (n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

operations :: [(String, Op)]
operations = [("uncheckedShiftL#", OLShl), ("uncheckedShiftRL#", OLUShr)]

edgeInputs :: [Word64]
edgeInputs = [0, 1, 2, 3, 7, 13, 21, maxBound, maxBound - 1,
  9223372036854775808, 9223372036854775807, 9223372036854775809,
  12297829382473034410, 6148914691236517205, 81985529216486895, 18364758544493064720]

-- Unbounded unsigned arithmetic is independent of the signed Int64 physical
-- interpreter above. Counts outside the GHC-defined range have NO oracle.
reference :: String -> Integer -> Integer -> Either String Integer
reference name value count
  | count < 0 || count > 63 = Left "undefined GHC count: no oracle result"
  | value < 0 || value >= 18446744073709551616 = Left "not a Word64 input"
  | otherwise = case name of
      "uncheckedShiftL#" -> Right ((value * 2 ^ count) `mod` 18446744073709551616)
      "uncheckedShiftRL#" -> Right (value `div` (2 ^ count))
      _ -> Left "unknown original Word shift"

modelChecks :: [(String, Bool)]
modelChecks =
  [("shift model " ++ name ++ " count " ++ show count ++ " input " ++ show x,
    accepted (document name [var first, lit (show count)]) (\plan ->
      case reference name (toInteger x) count of
        Right expected -> runPlan plan (fromIntegral x) 91 == Right (fromInteger expected, 91)
        Left _ -> False))
  | (name, _) <- operations, count <- [0, 1, 3, 31, 32, 63], x <- edgeInputs]

-- Named unsigned boundaries prevent a signed-right-shift implementation from
-- agreeing only on low-bit examples. Bank1 must remain untouched as well.
boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [("unsigned boundary " ++ label,
    accepted (document name [var first, lit (show count)]) (\plan ->
      runPlan plan (fromInteger input) 91 == Right (fromInteger expected, 91)
        && reference name input count == Right expected))
  | (label, name, input, count, expected) <-
      [("highbit right63 is1", "uncheckedShiftRL#", 9223372036854775808, 63, 1)
      ,("max right63 is1", "uncheckedShiftRL#", 18446744073709551615, 63, 1)
      ,("highbit left1 wraps0", "uncheckedShiftL#", 9223372036854775808, 1, 0)
      ,("max left1 wraps", "uncheckedShiftL#", 18446744073709551615, 1, 18446744073709551614)
      ,("highbit right0 identity", "uncheckedShiftRL#", 9223372036854775808, 0, 9223372036854775808)
      ,("max left0 identity", "uncheckedShiftL#", 18446744073709551615, 0, 18446744073709551615)]]

-- Raw decode and manually constructed typed plans are separate obligations.
-- v1/v1.1 never gain shift vocabulary; unknown+old-v1 ops still decode then
-- refuse at validation. v1.2 retains its gate even with old-only code.
gateChecks :: [(String, Bool)]
gateChecks = concat [checks name physical | (name, physical) <- operations]
  where
    checks name physical = case project (document name [var first, lit "3"]) of
      Left _ -> [("gate prerequisites", False)]
      Right plan ->
        let withGate gate value = value {pAdmission = (pAdmission value) {aGate = gate}}
            raw value = parseJson (encodePlan value) >>= decodePlan
            oldOnly = plan {pCode = expectedCode [OLLoad 2, OLdcLong 3] OLAdd}
            (bitOp, bitWire) = case physical of
              OLShl -> (OLAnd, "land")
              _ -> (OLXor, "lxor")
            bitOnly = plan {pCode = expectedCode [OLLoad 2, OLdcLong 3] bitOp}
            wire = case physical of OLShl -> "lshl"; _ -> "lushr"
            extraKeys = case parseJson (encodePlan plan) of
              Right value -> decodePlan (alter [Key "code", Index 8] (put "extra" (JBool True)) value)
              Left why -> Left why
        in [(name ++ " v1.2 explicit", aGate (pAdmission plan) == planGateV12 && roundTrip plan)
           ,(name ++ " v1 typed refusal", refused (validatePlan (withGate planGate plan)))
           ,(name ++ " v1 raw unknown", raw (withGate planGate plan) == Left ("unknown op: " ++ wire))
           ,(name ++ " v1.1 typed refusal", refused (validatePlan (withGate planGateV11 plan)))
           ,(name ++ " v1.1 raw unknown", raw (withGate planGateV11 plan) == Left ("unknown op: " ++ wire))
           ,(name ++ " unknown typed refusal", refused (validatePlan (withGate "native-plan-v9" plan)))
           ,(name ++ " unknown raw shift", raw (withGate "native-plan-v9" plan) == Left ("unknown op: " ++ wire))
           ,(name ++ " old-only v1.2 retained", validatePlan oldOnly == Right () && roundTrip oldOnly
                && aGate (pAdmission oldOnly) == planGateV12)
           ,(name ++ " v1.2 bit additive", validatePlan bitOnly == Right () && roundTrip bitOnly)
           ,(name ++ " unknown old decode/typed split", case raw (withGate "native-plan-v9" oldOnly) of
                Right back -> aGate (pAdmission back) == "native-plan-v9" && refused (validatePlan back)
                Left _ -> False)
           ,(name ++ " unknown bit raw refusal", raw (withGate "native-plan-v9" bitOnly) == Left ("unknown op: " ++ bitWire))
           ,(name ++ " bare shift keys", refused extraKeys)]

-- Tests consume the provider's frozen adjacency/range rule; this file never
-- implements a shadow validator. The dynamic iload case is otherwise typed
-- correctly, so stack typing alone cannot satisfy its expected refusal.
constantPolicyChecks :: [(String, Bool)]
constantPolicyChecks = concat [checks name physical | (name, physical) <- operations]
  where
    checks name physical = case project (document name [var first, lit "3"]) of
      Left _ -> [("constant policy prerequisites", False)]
      Right plan ->
        [(name ++ " out-of-range immediate " ++ show count, refused (validatePlan
            (plan {pCode = expectedCode [OLLoad 2, OLdcInt count] physical})))
          | count <- [-1, 64, -2147483648, 2147483647]]
        ++ [(name ++ " dynamic INT refuses", refused (validatePlan (plan
              {pSlots = pSlots plan ++ [SlotDecl 6 1 TyInt], pCode = expectedCode
                [OLLoad 2, OLdcInt 3, OIStore 6, OILoad 6] physical})))
           ,(name ++ " intervening label refuses", refused (validatePlan
              (plan {pCode = expectedCode [OLLoad 2, OLdcInt 3, OLabel "mid" [0, 1, 2]] physical})))
           ,(name ++ " LONG count refuses", refused (validatePlan
              (plan {pCode = expectedCode [OLLoad 2, OLdcLong 3] physical})))
           ,(name ++ " REF count refuses", refused (validatePlan
              (plan {pCode = expectedCode [OLLoad 2, OALoad 1] physical})))
           ,(name ++ " reversed stack refuses", refused (validatePlan
              (plan {pCode = expectedCode [OLdcInt 3, OLLoad 2] physical})))]

-- Original prior source gates stay disjoint from shifts. Parent route counts
-- are not an oracle; these are direct old APIs over the same full bindings.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks = concat [checks name | (name, _) <- operations]
  ++ [("old admission emitter remains v1", emitAdmission worker docHash sourceHash
        == Right (Admission worker docHash sourceHash planGate))]
  where
    worker = WorkerIdent "main" "Main" "rawWordShiftL3" "v"
    checks name =
      let doc = document name [var first, lit "3"]
      in [("LT refuses " ++ name, refused (projectMvpWorker wanted binaryMethod docHash sourceHash doc))
         ,("Eq refuses " ++ name, refused (projectEqualWorker wanted binaryMethod docHash sourceHash doc))
         ,("Arithmetic refuses " ++ name, refused (projectArithmeticPlan wanted binaryMethod docHash sourceHash doc))
         ,("Predicate refuses " ++ name, refused (projectPredicatePlan wanted binaryMethod docHash sourceHash doc))
         ,("Chain refuses " ++ name, refused (projectChainPlan wanted binaryMethod docHash sourceHash doc))
         ,("ChainThree refuses " ++ name, refused (projectChainThreePlan wanted binaryMethod docHash sourceHash doc))
         ,("OrderCase refuses " ++ name, refused (projectOrderCasePlan wanted binaryMethod docHash sourceHash doc))
         ,("NeqCase refuses " ++ name, refused (projectNeqCasePlan wanted binaryMethod docHash sourceHash doc))
         ,("Negate refuses " ++ name, refused (projectNegatePlan wanted method docHash sourceHash doc))
         ,("Word refuses " ++ name, refused (projectWordPlan wanted binaryMethod docHash sourceHash doc))
         ,("Complement refuses " ++ name, refused (projectWordComplementPlan wanted method docHash sourceHash doc))
         ,("Literal refuses " ++ name, refused (projectWordLiteralPlan wanted method docHash sourceHash doc))
         ,("Word2Int refuses " ++ name, refused (projectWord2IntPlan wanted method docHash sourceHash doc))
         ,("Int2Word refuses " ++ name, refused (projectInt2WordPlan wanted method docHash sourceHash doc))
         ,("WordBit refuses " ++ name, refused (projectWordBitPlan wanted binaryMethod docHash sourceHash doc))
         ,("WordBitLiteral refuses " ++ name, refused (projectWordBitLiteralPlan wanted method docHash sourceHash doc))
         ,("IntBit refuses " ++ name, refused (projectIntBitPlan wanted binaryMethod docHash sourceHash doc))
         ,("IntBitLiteral refuses " ++ name, refused (projectIntBitLiteralPlan wanted method docHash sourceHash doc))
         ,("Int64ToInt refuses " ++ name, refused (projectInt64ToIntPlan wanted method docHash sourceHash doc))
         ,("IntShiftLiteral refuses " ++ name, refused (projectIntShiftLiteralPlan wanted method docHash sourceHash doc))]

reverseLaneChecks :: [(String, Bool)]
reverseLaneChecks =
  [("Int source refuses Word lane " ++ name,
      refused (project intDoc)
        && case projectIntShiftLiteralPlan wanted method docHash sourceHash intDoc of
          Right plan -> validatePlan plan == Right ()
          Left _ -> False)
  | name <- ["uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"]
  , let intDoc = alter formalPath (put "reps" (JArr [JStr "int"]))
          (alter rhsPath (put "type_reps" (JArr [JStr "int"]))
            (alter bodyPath (put "result_reps" (JArr [JStr "int"]))
              (document name [var first, lit "3"])))]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ boundaryChecks ++ gateChecks ++ constantPolicyChecks ++ crossLaneChecks ++ reverseLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordShiftLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
