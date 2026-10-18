-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Word# dynamic-count shift v1.3 source/physical-plan controls.
-- Synthetic models are not captured frontend output or a native oracle;
-- full original document validation/hash/actual target binding is caller-owned.
-- Fresh fixture direct-binary original-op capture and native/JAR are UNRUN.
-- Int64/Word64 physical shifts are checked by independent Integer arithmetic.
-- Provider 7de96384 supplies the frozen v1.3 definitions/typed policy.
-- These NEW focused Haskell controls and original fixture are still UNRUN.
-- Strict build: pinned GHC -Wall -Werror, base, existing module import paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Word (Word64)
import Data.Int (Int32, Int64)
import Data.List (isInfixOf)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import IntShiftLiteral (projectIntShiftLiteralPlan)
import WordShift (projectDynShiftLWordPlan, projectDynShiftRLWordPlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)
import WordProject (projectWordPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanLower (emitAdmission)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wantedL, wantedRL :: WantedWorker
wantedL = WantedWorker "main" "Main" "rawDynShiftLWord" "v"
wantedRL = WantedWorker "main" "Main" "rawDynShiftRLWord" "v"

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

first, second, third, globalL, globalRL :: JVal
first = local "x" "0"
second = local "n" "1"
third = local "z" "9"
globalL = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawDynShiftLWord"), ("ns", JStr "v"), ("unit", JStr "main")]
globalRL = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawDynShiftRLWord"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

argWord, argInt :: JVal -> JVal
argWord ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]
argInt ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

entryFor :: JVal -> String -> [JVal] -> JVal
entryFor global operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argWord first, argInt second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]

documentFor :: JVal -> String -> [JVal] -> JVal
documentFor global operation operands = JObj [("bindings", JArr [entryFor global operation operands])]

baseL, baseRL :: JVal
baseL = documentFor globalL "uncheckedShiftL#" [var first, var second]
baseRL = documentFor globalRL "uncheckedShiftRL#" [var first, var second]

projectL, projectRL :: JVal -> Either String Plan
projectL = projectDynShiftLWordPlan wantedL method docHash sourceHash
projectRL = projectDynShiftRLWordPlan wantedRL method docHash sourceHash

type Lane = (String, Op, JVal -> Either String Plan, JVal)

lanes :: [Lane]
lanes = [("uncheckedShiftL#", OLShl, projectL, baseL)
        ,("uncheckedShiftRL#", OLUShr, projectRL, baseRL)]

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

bindingPath, rhsPath, bodyPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]

formalPath0, formalPath1, operandPath0, operandPath1 :: [Step]
formalPath0 = rhsPath ++ [Key "args", Index 0]
formalPath1 = rhsPath ++ [Key "args", Index 1]
operandPath0 = bodyPath ++ [Key "args", Index 0]
operandPath1 = bodyPath ++ [Key "args", Index 1]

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

-- Pin the observable physical ABI: source order, binary banks 0/1, cat-2
-- local intervals, the adjacent lload/l2i/shift conversion triple, single
-- w0 result and explicit RETURN.
expectedCode :: Op -> [Op]
expectedCode operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  ]
  ++ [OLLoad 2, OLLoad 4, OL2I, operation, OLStore 6]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks lanes
  where
    checks (name, physical, project, base) =
      [("physical " ++ name ++ " dynamic count",
        accepted project base (\plan ->
          pCode plan == expectedCode physical
            && length (pCode plan) == 23 && roundTrip plan))
      ,("slots admission and bindings " ++ name, accepted project base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
            && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
            && pMethod plan == method
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV13))
      ,("bind group " ++ name, accepted project (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False),
            ("binds", JArr [entryFor (workerGlobal name) name [var first, var second]])]])]) roundTrip)
      ,("key order irrelevant " ++ name, accepted project (reverseObjects base) roundTrip)
      ,("largest formal ordinals " ++ name, accepted project
          (alter (operandPath1 ++ [Key "var"]) (put "ord" (JNum "2147483647"))
            (alter (operandPath0 ++ [Key "var"]) (put "ord" (JNum "2147483647"))
              (alter formalPath1 (put "id" (local "n" "2147483647"))
                (alter formalPath0 (put "id" (local "x" "2147483647")) base)))) roundTrip)
      ,("consistent renamed formals " ++ name, accepted project (renamed base) roundTrip)
      ,("global ordinal retained at selection " ++ name, accepted project
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)]
    workerGlobal "uncheckedShiftL#" = globalL
    workerGlobal _ = globalRL
    renamed doc = alter (operandPath1 ++ [Key "var"]) (const (local "b" "5"))
      (alter (operandPath0 ++ [Key "var"]) (const (local "a" "3"))
        (alter formalPath1 (put "id" (local "b" "5"))
          (alter formalPath0 (put "id" (local "a" "3")) doc)))

negativeDocuments :: [(String, JVal -> Either String Plan, JVal)]
negativeDocuments = concatMap documents lanes
  where
    documents (name, _, project, base) =
      [(name ++ " " ++ label, project, doc) | (label, doc) <- negatives name base]
    negatives name base =
      [ ("no top-level binding", JObj [("bindings", JArr [])])
      , ("ambiguous top-level binding", JObj [("bindings", JArr
          [entryFor (workerGlobal name) name [var first, var second]
          ,entryFor (workerGlobal name) name [var first, var second]])])
      , ("nested binding cannot select", JObj [("bindings", JArr
          [JObj [("body", entryFor (workerGlobal name) name [var first, var second])]])])
      , ("duplicate document key", duplicate "bindings" (JArr []) base)
      , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
      , ("duplicate identity field", alter (operandPath0 ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
      , ("unknown identity field", alter (operandPath0 ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
      , ("value formal is qualified", alter (formalPath0 ++ [Key "id"])
          (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      , ("count formal is qualified", alter (formalPath1 ++ [Key "id"])
          (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      , ("value formal ordinal missing", alter (formalPath0 ++ [Key "id"]) (dropKey "ord") base)
      , ("count formal ordinal missing", alter (formalPath1 ++ [Key "id"]) (dropKey "ord") base)
      , ("value formal ordinal string", alter (formalPath0 ++ [Key "id"]) (put "ord" (JStr "0")) base)
      , ("value operand ordinal missing", alter (operandPath0 ++ [Key "var"]) (dropKey "ord") base)
      , ("count operand ordinal missing", alter (operandPath1 ++ [Key "var"]) (dropKey "ord") base)
      , ("fully qualified value decoy", alter (operandPath0 ++ [Key "var"])
          (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      , ("fully qualified count decoy", alter (operandPath1 ++ [Key "var"])
          (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      , ("value operand has var and lit", alter operandPath0 (put "lit" (JObj [])) base)
      , ("value operand has extra field", alter operandPath0 (put "extra" (JBool True)) base)
      , ("empty value operand", alter operandPath0 (const (JObj [])) base)
      , ("missing operation", alter bodyPath (dropKey "op") base)
      , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr name)) base)
      , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
      , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
      , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
      , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
      , ("one formal", alter rhsPath (put "args" (JArr [argWord first])) base)
      , ("three formals", alter rhsPath (put "args" (JArr [argWord first, argInt second, argInt third])) base)
      , ("both word formals", alter rhsPath (put "args" (JArr [argWord first, argWord second])) base)
      , ("both int formals", alter rhsPath (put "args" (JArr [argInt first, argInt second])) base)
      , ("swapped formal reps", alter rhsPath (put "args" (JArr [argInt first, argWord second])) base)
      , ("literal count refuses", documentFor (workerGlobal name) name [var first, lit "3"])
      , ("both literals refuse", documentFor (workerGlobal name) name [lit "0", lit "3"])
      , ("swapped value/count refuses", documentFor (workerGlobal name) name [var second, var first])
      , ("same var twice refuses", documentFor (workerGlobal name) name [var first, var first])
      , ("undeclared count var refuses", documentFor (workerGlobal name) name [var first, var third])
      , ("undeclared value var refuses", documentFor (workerGlobal name) name [var third, var second])
      , ("count has var and lit", alter operandPath1 (put "lit" (JObj [])) base)
      , ("count outer extra key", alter operandPath1 (put "extra" (JBool True)) base)
      , ("value outer extra key", alter operandPath0 (put "extra" (JBool True)) base)
      , ("empty count operand", alter operandPath1 (const (JObj [])) base)
      , ("capture", alter rhsPath (put "free" (JArr [first])) base)
      , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
      , ("missing update", alter rhsPath (dropKey "update") base)
      , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
      , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word"])) base)
      , ("zero-width value formal", alter formalPath0 (put "reps" (JArr [])) base)
      , ("zero-width count formal", alter formalPath1 (put "reps" (JArr [])) base)
      , ("multi-rep value formal", alter formalPath0 (put "reps" (JArr [JStr "word", JStr "word"])) base)
      , ("multi-rep count formal", alter formalPath1 (put "reps" (JArr [JStr "int", JStr "int"])) base)
      , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
      , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
      , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
      , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "word", JStr "word"])) base)
      , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
      ]
      ++ [("value operand identity " ++ fieldName, alter (operandPath0 ++ [Key "var"]) (put fieldName value) base)
          | (fieldName, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
              ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
      ++ [("wanted binding " ++ fieldName, alter (bindingPath ++ [Key "binder", Key "id"]) (put fieldName (JStr "other")) base)
          | fieldName <- ["unit", "module", "name", "ns", "entity"]]
      ++ [("value formal rep " ++ rep, alter formalPath0 (put "reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "int", "int8", "int32", "int64", "word64", "addr", "void"]]
      ++ [("count formal rep " ++ rep, alter formalPath1 (put "reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int8", "int32", "int64", "word64", "addr", "void"]]
      ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "int", "int64", "word64", "void"]]
      ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "int", "int64", "word64", "void"]]
      ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
          | mode <- ["updatable", "single-shot", "unknown"]]
      ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
          | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
      ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
          | operation <- ["+#", "-#", "*#", "andI#", "orI#", "xorI#", "uncheckedIShiftL#", "uncheckedIShiftRA#",
              "uncheckedIShiftRL#", "uncheckedShiftRA#", "narrow8Word#",
              "uncheckedShiftLInt8#", "uncheckedShiftRAInt8#", "uncheckedShiftRLInt8#"]]
      ++ [("bad ordinal " ++ ordinal, alter (formalPath0 ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
          | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
      ++ [("bad count ordinal " ++ ordinal, alter (formalPath1 ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
          | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
    workerGlobal "uncheckedShiftL#" = globalL
    workerGlobal _ = globalRL

-- A synthetic two-formal app wrapper remains outside the binary direct gate.
-- This is a refusal model, not a claim about a captured compiler worker name.
twoArgWrapper :: JVal
twoArgWrapper = alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "rawDynWrapper"))
  (alter rhsPath (put "args" (JArr [argWord first, argInt second]))
    (alter bodyPath (const (JObj [("e", JStr "app"), ("fun", globalL), ("args", JArr [var second])])) baseL))

parameterChecks :: [(String, Bool)]
parameterChecks = paramFor "uncheckedShiftL#" projectDynShiftLWordPlan wantedL baseL
    ++ paramFor "uncheckedShiftRL#" projectDynShiftRLWordPlan wantedRL baseRL
    ++ [("L lane refuses RL document", refused (projectL baseRL))
       ,("RL lane refuses L document", refused (projectRL baseL))]
  where
    paramFor name dyn wanted base =
      [(name ++ " bad method name " ++ show methodName, refused
        (dyn wanted (method {mName = methodName}) docHash sourceHash base))
        | methodName <- ["", "b", "b-1", "b1x"]]
      ++ [(name ++ " bad owner " ++ show owner, refused
            (dyn wanted (method {mOwner = owner}) docHash sourceHash base))
          | owner <- ["", "java/lang/Object", "hs/main.Main"]]
      ++ [(name ++ " bad doc hash " ++ show hash, refused
            (dyn wanted method hash sourceHash base))
          | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
      ++ [(name ++ " bad source hash", refused
            (dyn wanted method docHash "not-a-hash" base))
         ,(name ++ " unknown namespace", refused
            (dyn wanted (wanted {wwNs = "c"}) method docHash sourceHash base))
         ,(name ++ " empty wanted identity", refused
            (dyn wanted (wanted {wwName = ""}) method docHash sourceHash base))
         ,(name ++ " case diagnostic", containsRefusal "not a direct op"
            (dyn wanted method docHash sourceHash (alter bodyPath (put "e" (JStr "case")) base)))
         ,(name ++ " two-argument app wrapper refuses", refused
            (projectDynShiftLWordPlan (wantedL {wwName = "rawDynWrapper"}) method docHash sourceHash twoArgWrapper))]

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name project base | (name, _, project, base) <- lanes]
  where
    checks name project base = case project base of
      Left _ -> [(name ++ " layout prerequisites", False)]
      Right plan ->
        let code = pCode plan
            at replaced = plan {pCode = replaced}
            insertAt index op ops = take index ops ++ [op] ++ drop index ops
            mid = OLabel "mid" [0, 1, 2, 4]
        in [(name ++ " overlap refuses", refused (validatePlan (plan
              {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
           ,(name ++ " slot limit refuses", refused (validatePlan (plan
              {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
           ,(name ++ " category-two split refuses", refused (validatePlan (plan
              {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]})))
           ,(name ++ " count-half local load refuses", refused (validatePlan (at
              (map (\operation -> if operation == OLLoad 4 then OLLoad 5 else operation) code))))
           ,(name ++ " value-half local load refuses", refused (validatePlan (at
              (map (\operation -> if operation == OLLoad 2 then OLLoad 3 else operation) code))))
           ,(name ++ " uninitialized count slot refuses", refused (validatePlan (plan
              {pSlots = filter (/= SlotDecl 4 2 TyLong) (pSlots plan)})))
           ,(name ++ " uninitialized result refuses", refused (validatePlan (at
              (filter (/= OLStore 6) code))))
           ,(name ++ " instruction limit refuses", refused (validatePlan (at
              (code ++ replicate limitMaxInstructions OIReturn))))
           ,(name ++ " LONG underflow refuses", refused (validatePlan (at
              (filter (/= OLLoad 2) code))))
           ,(name ++ " INT-fed conversion refuses", refused (validatePlan (at
              (map (\operation -> if operation == OLLoad 4 then OLdcInt 3 else operation) code))))
           ,(name ++ " interrupted conversion refuses", refused (validatePlan (at
              (filter (/= OL2I) code))))
           ,(name ++ " label between conversion and shift refuses", refused (validatePlan (at
              (insertAt 14 mid code))))
           ,(name ++ " label between count load and conversion refuses", refused (validatePlan (at
              (insertAt 13 mid code))))]

-- A small independent physical-traffic interpreter: Int64 performs JVM
-- signed shifts; logical shift sees Word64 bits; l2i keeps the low 32 bits.
-- Expected values below use unbounded Integer arithmetic, never this
-- interpreter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan x n = go (pCode plan) [] [] (x, n)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt count : ops) stack locals bank = go ops (Small count : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLALoad : ops) (Small 1 : BankValue : stack) locals bank = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide value : stack) locals bank =
      go ops stack ((slot, value) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just value -> go ops (Wide value : stack) locals bank
    go (OL2I : ops) (Wide value : stack) locals bank =
      go ops (Small (toInteger (fromIntegral value :: Int32)) : stack) locals bank
    go (OLShl : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops (Wide (shiftL value (fromInteger count)) : stack) locals bank
    go (OLUShr : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops
          (Wide (fromIntegral (shiftR (fromIntegral value :: Word64) (fromInteger count))) : stack) locals bank
    go (OLAStore : ops) (Wide value : Small 0 : BankValue : stack) locals (_, countBank) =
      go ops stack locals (value, countBank)
    go (OLAStore : ops) (Wide value : Small 1 : BankValue : stack) locals (valueBank, _) =
      go ops stack locals (valueBank, value)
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
      "uncheckedShiftL#" -> Right ((value * 2 ^ count) `mod` 18446744073709551616)
      "uncheckedShiftRL#" -> Right (value `div` (2 ^ count))
      _ -> Left "unknown original Word shift"

modelChecks :: [(String, Bool)]
modelChecks =
  [("shift model " ++ name ++ " count " ++ show count ++ " input " ++ show x,
    accepted project base (\plan ->
      case reference name (toInteger x) count of
        Right expected -> runPlan plan (fromIntegral x) (fromInteger count)
          == Right (fromInteger expected, fromInteger count)
        Left _ -> False))
  | (name, _, project, base) <- lanes, count <- [0, 1, 3, 31, 32, 63], x <- edgeInputs]

-- Named unsigned boundaries prevent a signed-right-shift implementation from
-- agreeing only on low-bit examples. Bank1 must remain untouched as well.
boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [("unsigned boundary " ++ label,
    accepted project base (\plan ->
      runPlan plan (fromInteger input) (fromInteger count)
        == Right (fromInteger expected, fromInteger count)
        && reference name input count == Right expected))
  | (label, name, project, base, input, count, expected) <-
      [("highbit right63 is1", "uncheckedShiftRL#", projectRL, baseRL, 9223372036854775808, 63, 1)
      ,("max right63 is1", "uncheckedShiftRL#", projectRL, baseRL, 18446744073709551615, 63, 1)
      ,("highbit left1 wraps0", "uncheckedShiftL#", projectL, baseL, 9223372036854775808, 1, 0)
      ,("max left1 wraps", "uncheckedShiftL#", projectL, baseL, 18446744073709551615, 1, 18446744073709551614)
      ,("highbit right0 identity", "uncheckedShiftRL#", projectRL, baseRL, 9223372036854775808, 0, 9223372036854775808)
      ,("max left0 identity", "uncheckedShiftL#", projectL, baseL, 18446744073709551615, 0, 18446744073709551615)]]

-- Raw decode and manually constructed typed plans are separate obligations.
-- v1/v1.1/v1.2 never gain the conversion vocabulary; unknown+old-v1.2 ops
-- still decode then refuse at validation. v1.3 retains its gate even with
-- old-only code.
gateChecks :: [(String, Bool)]
gateChecks = concat [checks name physical project base | (name, physical, project, base) <- lanes]
  where
    checks name physical project base = case project base of
      Left _ -> [(name ++ " gate prerequisites", False)]
      Right plan ->
        let withGate gate value = value {pAdmission = (pAdmission value) {aGate = gate}}
            raw value = parseJson (encodePlan value) >>= decodePlan
            oldOnly = plan {pCode = literalCode physical}
            extraKeys = case parseJson (encodePlan plan) of
              Right value -> decodePlan (alter [Key "code", Index 13] (put "extra" (JBool True)) value)
              Left why -> Left why
        in [(name ++ " v1.3 explicit", aGate (pAdmission plan) == planGateV13 && roundTrip plan)
           ,(name ++ " v1 typed refusal", refused (validatePlan (withGate planGate plan)))
           ,(name ++ " v1 raw unknown", raw (withGate planGate plan) == Left "unknown op: l2i")
           ,(name ++ " v1.1 typed refusal", refused (validatePlan (withGate planGateV11 plan)))
           ,(name ++ " v1.1 raw unknown", raw (withGate planGateV11 plan) == Left "unknown op: l2i")
           ,(name ++ " v1.2 typed refusal", refused (validatePlan (withGate planGateV12 plan)))
           ,(name ++ " v1.2 raw unknown", raw (withGate planGateV12 plan) == Left "unknown op: l2i")
           ,(name ++ " unknown typed refusal", refused (validatePlan (withGate "native-plan-v9" plan)))
           ,(name ++ " unknown raw conversion", raw (withGate "native-plan-v9" plan) == Left "unknown op: l2i")
           ,(name ++ " old-only v1.3 retained", validatePlan oldOnly == Right () && roundTrip oldOnly
                && aGate (pAdmission oldOnly) == planGateV13)
           ,(name ++ " unknown old decode/typed split", case raw (withGate "native-plan-v9" arithOnly) of
                Right back -> aGate (pAdmission back) == "native-plan-v9" && refused (validatePlan back)
                Left _ -> False)
           ,(name ++ " bare conversion keys", refused extraKeys)]
    literalCode op =
      [ OLabel "entry" [0, 1]
      , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
      , OLLoad 2, OLdcInt 3, op, OLStore 4
      , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
      ]
    arithOnly = plan {pCode = arithCode}
    arithCode =
      [ OLabel "entry" [0, 1]
      , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
      , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
      , OLLoad 2, OLLoad 4, OLAdd, OLStore 6
      , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn
      ]

-- Tests consume the provider's frozen adjacency/conversion rule; this file
-- never implements a shadow validator. The iload-fed and stored cases are
-- otherwise typed correctly, so stack typing alone cannot satisfy their
-- expected refusals.
dynamicPolicyChecks :: [(String, Bool)]
dynamicPolicyChecks = concat [checks name physical project base | (name, physical, project, base) <- lanes]
  where
    checks name physical project base = case project base of
      Left _ -> [(name ++ " dynamic policy prerequisites", False)]
      Right plan ->
        let code = pCode plan
            prefix = take 11 code
            suffix = drop 15 code
            intSlot = pSlots plan ++ [SlotDecl 8 1 TyInt]
        in [(name ++ " iload-fed count refuses", refused (validatePlan (plan
              {pSlots = intSlot, pCode = prefix
                ++ [OLLoad 2, OLdcInt 3, OIStore 8, OILoad 8, physical, OLStore 6] ++ suffix})))
           ,(name ++ " stored conversion refuses", refused (validatePlan (plan
              {pSlots = intSlot, pCode = prefix
                ++ [OLLoad 2, OLLoad 4, OL2I, OIStore 8, OILoad 8, physical, OLStore 6] ++ suffix})))
           ,(name ++ " LONG count refuses", refused (validatePlan (plan
              {pCode = prefix ++ [OLLoad 2, OLdcLong 3, physical, OLStore 6] ++ suffix})))
           ,(name ++ " REF count refuses", refused (validatePlan (plan
              {pCode = prefix ++ [OLLoad 2, OALoad 1, OL2I, physical, OLStore 6] ++ suffix})))]
-- Original prior source gates stay disjoint from dynamic shifts. Parent route
-- counts are not an oracle; these are direct old APIs over the same bindings.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks = concat [checks name base | (name, _, _, base) <- lanes]
  ++ [("old admission emitter remains v1", emitAdmission worker docHash sourceHash
        == Right (Admission worker docHash sourceHash planGate))]
  where
    worker = WorkerIdent "main" "Main" "rawDynShiftLWord" "v"
    checks name base =
      [("LT refuses " ++ name, refused (projectMvpWorker wantedL binaryMethod docHash sourceHash base))
      ,("Eq refuses " ++ name, refused (projectEqualWorker wantedL binaryMethod docHash sourceHash base))
      ,("Arithmetic refuses " ++ name, refused (projectArithmeticPlan wantedL binaryMethod docHash sourceHash base))
      ,("Word refuses " ++ name, refused (projectWordPlan wantedL binaryMethod docHash sourceHash base))
      ,("WordShiftLiteral refuses " ++ name,
          refused (projectWordShiftLiteralPlan wantedL method docHash sourceHash base))
      ,("IntShiftLiteral refuses " ++ name,
          refused (projectIntShiftLiteralPlan wantedL method docHash sourceHash base))]

reverseLaneChecks :: [(String, Bool)]
reverseLaneChecks =
  [("Int dyn source refuses Word lane " ++ name, refused (project intDoc))
  | (project, name, intOp, base) <-
      [(projectL, "uncheckedShiftL#", "uncheckedIShiftL#", baseL)
      ,(projectRL, "uncheckedShiftRL#", "uncheckedIShiftRL#", baseRL)]
  , let intDoc = alter formalPath0 (put "reps" (JArr [JStr "int"]))
          (alter formalPath1 (put "reps" (JArr [JStr "int"]))
            (alter rhsPath (put "type_reps" (JArr [JStr "int"]))
              (alter bodyPath (put "result_reps" (JArr [JStr "int"]))
                (alter (bodyPath ++ [Key "op"]) (put "name" (JStr intOp)) base))))]
  ++ [("Word literal shape refuses dyn lane " ++ name, refused (project litDoc))
  | (name, project, litDoc) <-
      [("uncheckedShiftL#", projectL, litBaseL), ("uncheckedShiftRL#", projectRL, litBaseRL)]]
  ++ [("old literal boundaries intact",
      case projectWordShiftLiteralPlan wantedL method docHash sourceHash litCount3 of
        Right plan -> validatePlan plan == Right ()
        Left _ -> False)
     ,("old literal out-of-range intact",
      refused (projectWordShiftLiteralPlan wantedL method docHash sourceHash litCount64))]
  where
    litBaseL = alter bodyPath (put "args" (JArr [var first, lit "3"]))
      (alter rhsPath (put "args" (JArr [argWord first])) baseL)
    litBaseRL = alter bodyPath (put "args" (JArr [var first, lit "3"]))
      (alter rhsPath (put "args" (JArr [argWord first])) baseRL)
    litCount3 = documentFor globalL "uncheckedShiftL#" [var first, lit "3"]
    litCount64 = documentFor globalL "uncheckedShiftL#" [var first, lit "64"]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, project, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ boundaryChecks ++ gateChecks
        ++ dynamicPolicyChecks ++ crossLaneChecks ++ reverseLaneChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordShiftCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
