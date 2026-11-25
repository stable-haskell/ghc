-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Word64# dynamic-count shift v1.3 source/physical-plan
-- controls. Synthetic models are not captured frontend output or a native
-- oracle; full original document validation/hash/actual target binding is
-- caller-owned. Fresh fixture direct-binary original-op capture and
-- native/JAR are UNRUN. Unsigned 64-bit shifts are checked by independent
-- Integer arithmetic. Provider 7de96384 supplies the frozen v1.3
-- definitions/typed policy. These NEW focused Haskell controls and original
-- fixture are still UNRUN.
-- Strict build: pinned GHC -Wall -Werror, base, existing module import paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Word (Word64)
import Data.Int (Int32, Int64)
import Word64Shift (projectWord64ShiftPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wantedL, wantedRL :: WantedWorker
wantedL = WantedWorker "main" "Main" "rawDynShiftLWord64" "v"
wantedRL = WantedWorker "main" "Main" "rawDynShiftRLWord64" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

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
  ("name", JStr "rawDynShiftLWord64"), ("ns", JStr "v"), ("unit", JStr "main")]
globalRL = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawDynShiftRLWord64"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

argWord64, argInt :: JVal -> JVal
argWord64 ident = JObj [("id", ident), ("reps", JArr [JStr "word64"])]
argInt ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

entryFor :: JVal -> String -> [JVal] -> JVal
entryFor global operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argWord64 first, argInt second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word64"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]

documentFor :: JVal -> String -> [JVal] -> JVal
documentFor global operation operands = JObj [("bindings", JArr [entryFor global operation operands])]

baseL, baseRL :: JVal
baseL = documentFor globalL "uncheckedShiftL64#" [var first, var second]
baseRL = documentFor globalRL "uncheckedShiftRL64#" [var first, var second]

projectL, projectRL :: JVal -> Either String Plan
projectL = projectWord64ShiftPlan wantedL method docHash sourceHash
projectRL = projectWord64ShiftPlan wantedRL method docHash sourceHash

type Lane = (String, Op, JVal -> Either String Plan, JVal)

lanes :: [Lane]
lanes = [("uncheckedShiftL64#", OLShl, projectL, baseL)
        ,("uncheckedShiftRL64#", OLUShr, projectRL, baseRL)]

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
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV13))
      ,("bind group " ++ name, accepted project (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False),
            ("binds", JArr [entryFor (workerGlobal name) name [var first, var second]])]])]) roundTrip)
      ,("key order irrelevant " ++ name, accepted project (reverseObjects base) roundTrip)
      ,("consistent renamed formals " ++ name, accepted project (renamed base) roundTrip)
      ,("global ordinal retained at selection " ++ name, accepted project
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)]
    workerGlobal "uncheckedShiftL64#" = globalL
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
      , ("duplicate identity field", alter (operandPath0 ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
      , ("unknown identity field", alter (operandPath0 ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
      , ("value formal is qualified", alter (formalPath0 ++ [Key "id"])
          (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      , ("count formal is qualified", alter (formalPath1 ++ [Key "id"])
          (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
      , ("value formal ordinal missing", alter (formalPath0 ++ [Key "id"]) (dropKey "ord") base)
      , ("count formal ordinal missing", alter (formalPath1 ++ [Key "id"]) (dropKey "ord") base)
      , ("value operand ordinal missing", alter (operandPath0 ++ [Key "var"]) (dropKey "ord") base)
      , ("count operand ordinal missing", alter (operandPath1 ++ [Key "var"]) (dropKey "ord") base)
      , ("value operand has var and lit", alter operandPath0 (put "lit" (JObj [])) base)
      , ("empty value operand", alter operandPath0 (const (JObj [])) base)
      , ("missing operation", alter bodyPath (dropKey "op") base)
      , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
      , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
      , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
      , ("zero formals", alter rhsPath (put "args" (JArr [])) base)
      , ("one formal", alter rhsPath (put "args" (JArr [argWord64 first])) base)
      , ("three formals", alter rhsPath (put "args" (JArr [argWord64 first, argInt second, argInt third])) base)
      , ("both word64 formals", alter rhsPath (put "args" (JArr [argWord64 first, argWord64 second])) base)
      , ("both int formals", alter rhsPath (put "args" (JArr [argInt first, argInt second])) base)
      , ("swapped formal reps", alter rhsPath (put "args" (JArr [argInt first, argWord64 second])) base)
      , ("duplicate formal identities", alter formalPath1 (put "id" first) base)
      , ("literal count refuses", documentFor (workerGlobal name) name [var first, lit "3"])
      , ("both literals refuse", documentFor (workerGlobal name) name [lit "0", lit "3"])
      , ("swapped value/count refuses", documentFor (workerGlobal name) name [var second, var first])
      , ("same var twice refuses", documentFor (workerGlobal name) name [var first, var first])
      , ("undeclared count var refuses", documentFor (workerGlobal name) name [var first, var third])
      , ("undeclared value var refuses", documentFor (workerGlobal name) name [var third, var second])
      , ("count outer extra key", alter operandPath1 (put "extra" (JBool True)) base)
      , ("empty count operand", alter operandPath1 (const (JObj [])) base)
      , ("capture", alter rhsPath (put "free" (JArr [first])) base)
      , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
      , ("missing update", alter rhsPath (dropKey "update") base)
      , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word64"])) base)
      , ("zero-width value formal", alter formalPath0 (put "reps" (JArr [])) base)
      , ("zero-width count formal", alter formalPath1 (put "reps" (JArr [])) base)
      , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
      , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
      , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
      ]
      ++ [("value operand identity " ++ fieldName, alter (operandPath0 ++ [Key "var"]) (put fieldName value) base)
          | (fieldName, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
              ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
      ++ [("wanted binding " ++ fieldName, alter (bindingPath ++ [Key "binder", Key "id"]) (put fieldName (JStr "other")) base)
          | fieldName <- ["unit", "module", "name", "ns", "entity"]]
      ++ [("value formal rep " ++ rep, alter formalPath0 (put "reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int", "int8", "int32", "int64", "addr", "void"]]
      ++ [("count formal rep " ++ rep, alter formalPath1 (put "reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "word64", "int8", "int32", "int64", "addr", "void"]]
      ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int", "int64", "void"]]
      ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
          | rep <- ["lifted", "word", "int", "int64", "void"]]
      ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
          | mode <- ["updatable", "single-shot", "unknown"]]
      ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
          | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
      ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
          | operation <- ["+#", "plusWord64#", "plusWord#", "uncheckedShiftL#", "uncheckedShiftRL#",
              "uncheckedShiftRA#", "uncheckedShiftRA64#", "uncheckedIShiftL#", "uncheckedIShiftRA#",
              "uncheckedIShiftRL#", "narrow8Word#"]]
      ++ [("bad ordinal " ++ ordinal, alter (formalPath0 ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
          | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
      ++ [("bad count ordinal " ++ ordinal, alter (formalPath1 ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
          | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
    workerGlobal "uncheckedShiftL64#" = globalL
    workerGlobal _ = globalRL

parameterChecks :: [(String, Bool)]
parameterChecks = paramFor "uncheckedShiftL64#" projectWord64ShiftPlan wantedL baseL
    ++ paramFor "uncheckedShiftRL64#" projectWord64ShiftPlan wantedRL baseRL
    ++ [("L lane refuses RL document", refused (projectWord64ShiftPlan wantedL method docHash sourceHash baseRL))
       ,("RL lane refuses L document", refused (projectWord64ShiftPlan wantedRL method docHash sourceHash baseL))]
  where
    paramFor name project wanted base =
      [(name ++ " bank remap refuses " ++ show (x, y), refused
        (project wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
        | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)]]
      ++ [(name ++ " bad method name " ++ show methodName, refused
            (project wanted (method {msName = methodName}) docHash sourceHash base))
          | methodName <- ["", "b", "b-1", "b1x"]]
      ++ [(name ++ " bad owner " ++ show owner, refused
            (project wanted (method {msOwner = owner}) docHash sourceHash base))
          | owner <- ["", "java/lang/Object", "hs/main.Main"]]
      ++ [(name ++ " bad doc hash " ++ show hash, refused
            (project wanted method hash sourceHash base))
          | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
      ++ [(name ++ " bad source hash", refused
            (project wanted method docHash "not-a-hash" base))
         ,(name ++ " unknown namespace", refused
            (project (wanted {wwNs = "c"}) method docHash sourceHash base))
         ,(name ++ " empty wanted identity", refused
            (project (wanted {wwName = ""}) method docHash sourceHash base))]

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

-- A small independent physical-traffic interpreter: the value bank is
-- unsigned Word64 (logical shift sees Word64 bits); l2i keeps the low 32
-- bits of the count. Expected values below use unbounded Integer
-- arithmetic, never this interpreter.
data Value = FiberValue | BankValue | Small Integer | Wide Word64
  deriving (Eq, Show)

runPlan :: Plan -> Word64 -> Int64 -> Either String (Word64, Int64)
runPlan plan x n = go (pCode plan) [] [] (x, n)
  where
    go :: [Op] -> [Value] -> [(Int, Word64)] -> (Word64, Int64) -> Either String (Word64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt count : ops) stack locals bank = go ops (Small count : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLALoad : ops) (Small 1 : BankValue : stack) locals bank =
      go ops (Wide (fromIntegral (snd bank)) : stack) locals bank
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
      | count >= 0 && count <= 63 = go ops (Wide (shiftR value (fromInteger count)) : stack) locals bank
    go (OLAStore : ops) (Wide value : Small 0 : BankValue : stack) locals (_, countBank) =
      go ops stack locals (value, countBank)
    go (OLAStore : ops) (Wide value : Small 1 : BankValue : stack) locals (valueBank, _) =
      go ops stack locals (valueBank, fromIntegral value)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

edgeInputs :: [Word64]
edgeInputs = [0, 1, 2, 3, 7, 13, 21, maxBound, maxBound - 1,
  9223372036854775808, 9223372036854775807, 9223372036854775809,
  12297829382473034410, 6148914691236517205, 81985529216486895, 18364758544493064720]

-- Unbounded unsigned arithmetic is independent of the Word64 physical
-- interpreter above. Counts outside the GHC-defined range have NO oracle:
-- the projector admits only the dynamic var/var shape, and out-of-range
-- counts refuse here (never mask-and-accept).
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
    accepted project base (\plan ->
      case reference name (toInteger x) count of
        Right expected -> runPlan plan x (fromInteger count)
          == Right (fromInteger expected, fromInteger count)
        Left _ -> False))
  | (name, _, project, base) <- lanes, count <- [0, 1, 63], x <- edgeInputs]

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
    accepted project base (\plan ->
      runPlan plan (fromInteger input) (fromInteger count)
        == Right (fromInteger expected, fromInteger count)
        && reference name input count == Right expected))
  | (label, name, project, base, input, count, expected) <-
      [("highbit right63 is1", "uncheckedShiftRL64#", projectRL, baseRL, 9223372036854775808, 63, 1)
      ,("max right63 is1", "uncheckedShiftRL64#", projectRL, baseRL, 18446744073709551615, 63, 1)
      ,("highbit left1 wraps0", "uncheckedShiftL64#", projectL, baseL, 9223372036854775808, 1, 0)
      ,("max left1 wraps", "uncheckedShiftL64#", projectL, baseL, 18446744073709551615, 1, 18446744073709551614)
      ,("highbit right0 identity", "uncheckedShiftRL64#", projectRL, baseRL, 9223372036854775808, 0, 9223372036854775808)
      ,("max left0 identity", "uncheckedShiftL64#", projectL, baseL, 18446744073709551615, 0, 18446744073709551615)]]

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name project base | (name, _, project, base) <- lanes]
  where
    checks name project base = case project base of
      Left _ -> [(name ++ " layout prerequisites", False)]
      Right plan ->
        [("overlap refuses " ++ name, refused (validatePlan (plan
            {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
        ,("slot limit refuses " ++ name, refused (validatePlan (plan
            {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
        ,("category-two split refuses " ++ name, refused (validatePlan (plan
            {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]})))
        ,("uninitialized result refuses " ++ name, refused (validatePlan (plan
            {pCode = filter (/= OLStore 6) (pCode plan)})))
        ,("LONG underflow refuses " ++ name, refused (validatePlan (plan
            {pCode = filter (/= OLLoad 2) (pCode plan)})))]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, project, doc) <- negativeDocuments]
        ++ parameterChecks ++ modelChecks ++ oracleRefusals ++ boundaryChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word64ShiftCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
