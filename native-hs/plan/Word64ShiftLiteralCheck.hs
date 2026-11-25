-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Word64# constant-shift v1.2 source/physical-plan controls.
-- Synthetic models are not captured frontend output or a native oracle;
-- full original document validation/hash/actual target binding is caller-owned.
-- Fresh fixture direct-unary original-op capture and native/JAR are UNRUN.
-- Unsigned 64-bit shifts are checked by independent Integer arithmetic.
-- Provider c137601c supplies the frozen v1.2 definitions/typed policy.
-- These NEW focused Haskell controls and original fixture are still UNRUN.
-- Strict build: pinned GHC -Wall -Werror, base, existing module import paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Word (Word64)
import Data.Int (Int64)
import Data.List (isInfixOf)
import Word64ShiftLiteral (projectWord64ShiftLiteralPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wantedL, wantedRL :: WantedWorker
wantedL = WantedWorker "main" "Main" "rawWord64ShiftL3" "v"
wantedRL = WantedWorker "main" "Main" "rawWord64ShiftRL3" "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

first, second, globalL, globalRL :: JVal
first = local "x" "0"
second = local "n" "1"
globalL = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawWord64ShiftL3"), ("ns", JStr "v"), ("unit", JStr "main")]
globalRL = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawWord64ShiftRL3"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word64"]) ]

argInt :: JVal -> JVal
argInt ident = JObj [("id", ident), ("reps", JArr [JStr "int"]) ]

entryFor :: JVal -> String -> [JVal] -> JVal
entryFor global operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word64"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]

documentFor :: JVal -> String -> [JVal] -> JVal
documentFor global operation operands = JObj [("bindings", JArr [entryFor global operation operands])]

baseL, baseRL :: JVal
baseL = documentFor globalL "uncheckedShiftL64#" [var first, lit "3"]
baseRL = documentFor globalRL "uncheckedShiftRL64#" [var first, lit "3"]

projectL, projectRL :: JVal -> Either String Plan
projectL = projectWord64ShiftLiteralPlan wantedL method docHash sourceHash
projectRL = projectWord64ShiftLiteralPlan wantedRL method docHash sourceHash

type Lane = (String, Op, JVal -> Either String Plan, WantedWorker, JVal, JVal)

lanes :: [Lane]
lanes = [("uncheckedShiftL64#", OLShl, projectL, wantedL, globalL, baseL)
        ,("uncheckedShiftRL64#", OLUShr, projectRL, wantedRL, globalRL, baseRL)]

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

bindingPath, rhsPath, bodyPath, formalPath, operandPath, countPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
operandPath = bodyPath ++ [Key "args", Index 0]
countPath = bodyPath ++ [Key "args", Index 1]

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

containsRefusal :: String -> Either String a -> Bool
containsRefusal fragment (Left why) = fragment `isInfixOf` why
containsRefusal _ (Right _) = False

accepted :: (JVal -> Either String Plan) -> JVal -> (Plan -> Bool) -> Bool
accepted project doc predicate = case project doc of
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
positiveChecks = concatMap checks lanes
  where
    checks (name, physical, project, wanted, global, base) =
      [("physical " ++ name ++ " count " ++ show count,
        accepted project (documentFor global name [var first, lit (show count)]) (\plan ->
          pCode plan == expectedCode [OLLoad 2, OLdcInt count] physical
            && length (pCode plan) == 17 && roundTrip plan))
      | count <- counts]
      ++ [("slots admission and bindings " ++ name, accepted project base (\plan ->
              pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
              && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
              && pWorker plan == WorkerIdent "main" "Main" (wwName wanted) "v"
              && pMethod plan == method
              && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12))
         ,("bind group " ++ name, accepted project (JObj [("bindings", JArr
              [JObj [("kind", JStr "bind"), ("rec", JBool False),
                ("binds", JArr [entryFor global name [var first, lit "3"]])]])]) roundTrip)
         ,("key order irrelevant " ++ name, accepted project (reverseObjects base) roundTrip)
         ,("largest formal ordinal " ++ name, accepted project (alter (formalPath ++ [Key "id"])
              (put "ord" (JNum "2147483647"))
              (alter (operandPath ++ [Key "var"]) (put "ord" (JNum "2147483647")) base)) roundTrip)
         ,("consistent renamed formal y " ++ name, accepted project namedY roundTrip)
         ,("global ordinal retained at selection " ++ name, accepted project
              (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)]
      where
        namedY = alter (formalPath ++ [Key "id"]) (const (local "y" "0"))
          (alter (operandPath ++ [Key "var"]) (const (local "y" "0")) base)

negativeDocuments :: [(String, JVal -> Either String Plan, JVal)]
negativeDocuments = concatMap documents lanes
  where
    documents (name, _, project, _, global, base) =
      [(name ++ " " ++ label, project, doc) | (label, doc) <- negatives name global base]
    negatives name global base =
      [ ("no top-level binding", JObj [("bindings", JArr [])])
      , ("ambiguous top-level binding", JObj [("bindings", JArr
          [entryFor global name [var first, lit "1"], entryFor global name [lit "1", var first]])])
      , ("nested binding cannot select", JObj [("bindings", JArr
          [JObj [("body", entryFor global name [var first, lit "1"])]])])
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
      , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr name)) base)
      , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
      , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
      , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
      , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
      , ("two formals still refuse even with direct literal body",
          alter rhsPath (put "args" (JArr [arg first, argInt second])) base)
      , ("dynamic var/var body refuses even with value/count formals",
          alter rhsPath (put "args" (JArr [arg first, argInt second]))
            (documentFor global name [var first, var second]))
      , ("both literals refuse", documentFor global name [lit "0", lit "3"])
      , ("three formals", alter rhsPath (put "args" (JArr [arg first, argInt second, argInt (local "z" "0")])) base)
      , ("capture", alter rhsPath (put "free" (JArr [first])) base)
      , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
      , ("missing update", alter rhsPath (dropKey "update") base)
      , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
      , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word64"])) base)
      , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
      , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "word64", JStr "word64"])) base)
      , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
      , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
      , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
      , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "word64", JStr "word64"])) base)
      , ("same-formal var/var refuses", documentFor global name [var first, var first])
      , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
      ]
      ++ [("operand identity " ++ fieldName, alter (operandPath ++ [Key "var"]) (put fieldName value) base)
          | (fieldName, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
              ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
      ++ [("wanted binding " ++ fieldName, alter (bindingPath ++ [Key "binder", Key "id"]) (put fieldName (JStr "other")) base)
          | fieldName <- ["unit", "module", "name", "ns", "entity"]]
      ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int", "int8", "int32", "int64", "addr", "void"]]
      ++ [("value formal kept but count rep swapped to int",
          alter rhsPath (put "type_reps" (JArr [JStr "int"]))
            (alter bodyPath (put "result_reps" (JArr [JStr "int"])) base))]
      ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int", "int64", "void"]]
      ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int", "int64", "void"]]
      ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
          | mode <- ["updatable", "single-shot", "unknown"]]
      ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
          | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
      ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
          | operation <- ["+#", "-#", "*#", "plusWord64#", "and64#", "or64#", "xor64#",
              "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#", "uncheckedShiftRA64#",
              "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
              "uncheckedIShiftL64#", "uncheckedIShiftRA64#", "uncheckedIShiftRL64#",
              "word64ToWord#", "wordToWord64#", "int64ToWord64#"]]
      ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
          | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
      ++ [("noncanonical/out-of-range literal " ++ show digits, documentFor global name [var first, lit digits])
          | digits <- ["", "-", "+", "-1", "-0", "+0", "+1", "00", "01", "003", "64", "99", "100", "128",
              "2147483647", "-2147483648", "9223372036854775807", "-9223372036854775808", " 3", "3 ", "3.0", "3e0",
              "\x0663", "\xFF13", "3\n", "\t0", replicate 100 '9']]
      ++ [("literal type " ++ rep, documentFor global name [var first,
            alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
          | rep <- ["word", "word64", "int8", "int64", "float", "char"]]
      ++ [("literal structure " ++ label, documentFor global name [var first, value])
          | (label, value) <-
              [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (lit "1"))
              ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "1"))
              ,("missing value", alter [Key "lit"] (dropKey "value") (lit "1"))
              ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (lit "1"))
              ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (lit "1"))
              ,("not object", JObj [("lit", JStr "1")])]]
      ++ [("swapped value/count", documentFor global name [lit "3", var first])
         ,("undeclared dynamic count", documentFor global name [var first, var second])
         ,("count has var and lit", alter countPath (put "var" first) base)
         ,("count outer extra key", alter countPath (put "extra" (JBool True)) base)]

-- A synthetic two-formal app wrapper remains outside the unary direct gate.
-- This is a refusal model, not a claim about a captured compiler worker name.
twoArgWrapper :: JVal -> JVal -> JVal
twoArgWrapper global base = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawWord64LitWrapper"))
  (alter rhsPath (put "args" (JArr [arg first, argInt second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", global), ("args", JArr [var second])])) base))

parameterChecks :: [(String, Bool)]
parameterChecks = concatMap params lanes
  ++ [("L lane refuses RL document", refused (projectWord64ShiftLiteralPlan wantedL method docHash sourceHash baseRL))
     ,("RL lane refuses L document", refused (projectWord64ShiftLiteralPlan wantedRL method docHash sourceHash baseL))]
  where
    params (name, _, _, wanted, _, base) =
      [("bad method name " ++ name ++ " " ++ show methodName, refused
          (projectWord64ShiftLiteralPlan wanted (method {mName = methodName}) docHash sourceHash base))
      | methodName <- ["", "b", "b-1", "b1x"]]
      ++ [("bad owner " ++ name ++ " " ++ show owner, refused
            (projectWord64ShiftLiteralPlan wanted (method {mOwner = owner}) docHash sourceHash base))
         | owner <- ["", "java/lang/Object", "hs/main.Main"]]
      ++ [("bad doc hash " ++ name ++ " " ++ show hash, refused
            (projectWord64ShiftLiteralPlan wanted method hash sourceHash base))
          | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
      ++ [("bad source hash " ++ name, refused (projectWord64ShiftLiteralPlan wanted method docHash "not-a-hash" base))
         ,("unknown namespace " ++ name, refused
            (projectWord64ShiftLiteralPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
         ,("empty wanted identity " ++ name, refused
            (projectWord64ShiftLiteralPlan (wanted {wwName = ""}) method docHash sourceHash base))
         ,("case diagnostic " ++ name, containsRefusal "not a direct op"
            (projectWord64ShiftLiteralPlan wanted method docHash sourceHash (alter bodyPath (put "e" (JStr "case")) base)))
         ,("two-argument app wrapper refuses " ++ name, refused
            (projectWord64ShiftLiteralPlan (wanted {wwName = "rawWord64LitWrapper"}) method docHash sourceHash
              (twoArgWrapper (workerGlobal name) base)))]
    workerGlobal "uncheckedShiftL64#" = globalL
    workerGlobal _ = globalRL

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name project base | (name, _, project, _, _, base) <- lanes]
  where
    checks name project base = case project base of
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
      "uncheckedShiftL64#" -> Right ((value * 2 ^ count) `mod` 18446744073709551616)
      "uncheckedShiftRL64#" -> Right (value `div` (2 ^ count))
      _ -> Left "unknown original Word64 shift"

modelChecks :: [(String, Bool)]
modelChecks =
  [("shift model " ++ name ++ " count " ++ show count ++ " input " ++ show x,
    accepted project (documentFor global name [var first, lit (show count)]) (\plan ->
      case reference name (toInteger x) count of
        Right expected -> runPlan plan (fromIntegral x) 91 == Right (fromInteger expected, 91)
        Left _ -> False))
  | (name, _, project, _, global, _) <- lanes, count <- [0, 1, 63], x <- edgeInputs]

-- Out-of-range counts have no oracle and must refuse, not wrap: the model
-- itself declines 64 and -1.
oracleRefusals :: [(String, Bool)]
oracleRefusals =
  [("undefined count " ++ show count ++ " has no oracle for " ++ name,
    reference name 7 count == Left "undefined GHC count: no oracle result")
  | name <- ["uncheckedShiftL64#", "uncheckedShiftRL64#"], count <- [64, -1]]

-- Named unsigned boundaries prevent a signed-right-shift implementation from
-- agreeing only on low-bit examples. Bank1 must remain untouched as well.
boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [("unsigned boundary " ++ label,
    accepted project (documentFor global name [var first, lit (show count)]) (\plan ->
      runPlan plan (fromInteger input) 91 == Right (fromInteger expected, 91)
        && reference name input count == Right expected))
  | (label, name, project, global, input, count, expected) <-
      [("highbit right63 is1", "uncheckedShiftRL64#", projectRL, globalRL, 9223372036854775808, 63, 1)
      ,("max right63 is1", "uncheckedShiftRL64#", projectRL, globalRL, 18446744073709551615, 63, 1)
      ,("highbit left1 wraps0", "uncheckedShiftL64#", projectL, globalL, 9223372036854775808, 1, 0)
      ,("max left1 wraps", "uncheckedShiftL64#", projectL, globalL, 18446744073709551615, 1, 18446744073709551614)
      ,("highbit right0 identity", "uncheckedShiftRL64#", projectRL, globalRL, 9223372036854775808, 0, 9223372036854775808)
      ,("max left0 identity", "uncheckedShiftL64#", projectL, globalL, 18446744073709551615, 0, 18446744073709551615)]]

-- Raw decode and manually constructed typed plans are separate obligations.
-- v1/v1.1 never gain shift vocabulary; unknown+old-v1 ops still decode then
-- refuse at validation. v1.2 retains its gate even with old-only code.
gateChecks :: [(String, Bool)]
gateChecks = concat [checks name physical project base | (name, physical, project, _, _, base) <- lanes]
  where
    checks name physical project base = case project base of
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
constantPolicyChecks = concat [checks name physical project base | (name, physical, project, _, _, base) <- lanes]
  where
    checks name physical project base = case project base of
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

-- The old admission emitter stays at v1; this lane never widens it.
admissionCheck :: [(String, Bool)]
admissionCheck =
  [("old admission emitter remains v1", emitAdmission worker docHash sourceHash
        == Right (Admission worker docHash sourceHash planGate))]
  where
    worker = WorkerIdent "main" "Main" "rawWord64ShiftL3" "v"

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, project, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ oracleRefusals ++ boundaryChecks
        ++ gateChecks ++ constantPolicyChecks ++ admissionCheck
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word64ShiftLiteralCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
