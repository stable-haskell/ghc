-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Int64# dynamic/literal-count shift v1.3
-- source/physical-plan controls. Synthetic models are not captured frontend
-- output or a native oracle; full original document validation/hash/actual
-- target binding is caller-owned. Fresh fixture two-formal original-op
-- capture and native/JAR are UNRUN. Counts outside 0..63 are GHC-undefined
-- and carry no oracle result; JVM low-6-bit masking is an implementation
-- fact, never a compatibility claim. Strict build: pinned GHC -Wall -Werror,
-- base, existing module import paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Word (Word64)
import Int64Shift (projectInt64ShiftPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV13)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wantedL, wantedRA, wantedRL :: WantedWorker
wantedL = WantedWorker "main" "Main" "rawDynShiftL64" "v"
wantedRA = WantedWorker "main" "Main" "rawDynShiftRA64" "v"
wantedRL = WantedWorker "main" "Main" "rawDynShiftRL64" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

valueFormal, countFormal :: JVal
valueFormal = local "x" "0"
countFormal = local "n" "1"

var :: JVal -> JVal
var ident = JObj [("var", ident)]

litInt :: String -> JVal
litInt digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

arg :: String -> JVal -> JVal
arg rep ident = JObj [("id", ident), ("reps", JArr [JStr rep])]

entry :: String -> String -> [JVal] -> [JVal] -> JVal
entry worker operation formals operands = JObj
  [("binder", JObj [("exported", JBool True)
    ,("id", JObj [("entity", JStr "binding"), ("module", JStr "Main"),
      ("name", JStr worker), ("ns", JStr "v"), ("unit", JStr "main")])
    ,("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr formals), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int64"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int64"]), ("update", JStr "reentrant")])]

document :: String -> String -> [JVal] -> [JVal] -> JVal
document worker operation formals operands =
  JObj [("bindings", JArr [entry worker operation formals operands])]

formals :: [JVal]
formals = [arg "int64" valueFormal, arg "int" countFormal]

baseL, baseRA, baseRL :: JVal
baseL = document "rawDynShiftL64" "uncheckedIShiftL64#" formals [var valueFormal, var countFormal]
baseRA = document "rawDynShiftRA64" "uncheckedIShiftRA64#" formals [var valueFormal, var countFormal]
baseRL = document "rawDynShiftRL64" "uncheckedIShiftRL64#" formals [var valueFormal, var countFormal]

litDoc :: String -> String -> String -> JVal
litDoc worker operation digits =
  document worker operation formals [var valueFormal, litInt digits]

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

bindingPath, rhsPath, bodyPath, formalPath, valuePath, countPath :: [Step]
bindingPath = [Key "bindings", Index 0]
rhsPath = bindingPath ++ [Key "rhs"]
bodyPath = rhsPath ++ [Key "body"]
formalPath = rhsPath ++ [Key "args", Index 0]
countFormalPath :: [Step]
countFormalPath = rhsPath ++ [Key "args", Index 1]
valuePath = bodyPath ++ [Key "args", Index 0]
countPath = bodyPath ++ [Key "args", Index 1]

projectL, projectRA, projectRL :: JVal -> Either String Plan
projectL = projectInt64ShiftPlan wantedL method docHash sourceHash
projectRA = projectInt64ShiftPlan wantedRA method docHash sourceHash
projectRL = projectInt64ShiftPlan wantedRL method docHash sourceHash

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

-- Pin the observable physical ABI: banked 2/4 inputs, adjacent lload/l2i/
-- shift triple (dynamic) or adjacent ldc_int/shift pair (literal), cat-2
-- slot6 result, single bank0 write and explicit RETURN2.
expectedDynamic :: Op -> [Op]
expectedDynamic operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLLoad 4, OL2I, operation, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn
  ]

expectedLiteral :: Op -> Integer -> [Op]
expectedLiteral operation count =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLdcInt count, operation, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn
  ]

operations :: [(String, String, Op, JVal -> Either String Plan, JVal)]
operations =
  [ ("uncheckedIShiftL64#", "rawDynShiftL64", OLShl, projectL, baseL)
  , ("uncheckedIShiftRA64#", "rawDynShiftRA64", OLShr, projectRA, baseRA)
  , ("uncheckedIShiftRL64#", "rawDynShiftRL64", OLUShr, projectRL, baseRL)
  ]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks operations
  where
    checks (name, worker, physical, project, doc) =
      [ ("physical " ++ name ++ " dynamic count",
        accepted project doc (\plan ->
          pCode plan == expectedDynamic physical
            && length (pCode plan) == 23 && roundTrip plan))
      , (name ++ " slots admission and bindings",
        accepted project doc (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
            && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
            && pMethod plan == MethodRef "hs/main/Main" "b7"
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV13))
      , (name ++ " gate is v1.3", case project doc of
          Right plan -> aGate (pAdmission plan) == planGateV13
          Left _ -> False)
      , (name ++ " key order irrelevant", accepted project (reverseObjects doc) roundTrip)
      , (name ++ " consistent renamed formals",
        accepted project (renameFormals doc) roundTrip)
      ]
      ++ [ ("literal count " ++ count ++ " " ++ name, accepted project
              (litDoc worker name count) (\plan ->
                pCode plan == expectedLiteral physical (read count)
                  && length (pCode plan) == 22 && roundTrip plan))
          | count <- ["0", "1", "63"] ]

renameFormals :: JVal -> JVal
renameFormals doc =
  alter (formalPath ++ [Key "id"]) (const (local "a" "3"))
    (alter (valuePath ++ [Key "var"]) (const (local "a" "3"))
      (alter (countFormalPath ++ [Key "id"]) (const (local "b" "5"))
        (alter (countPath ++ [Key "var"]) (const (local "b" "5")) doc)))

negativeDocuments :: JVal -> [(String, JVal)]
negativeDocuments doc =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("duplicate document key", duplicate "bindings" (JArr []) doc)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) doc)
  , ("duplicate identity field", alter (valuePath ++ [Key "var"]) (duplicate "name" (JStr "x")) doc)
  , ("unknown identity field", alter (valuePath ++ [Key "var"]) (put "parent" (JStr "decoy")) doc)
  , ("duplicate formal identities", alter rhsPath (put "args" (JArr [arg "int64" valueFormal, arg "int" valueFormal])) doc)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) doc)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") doc)
  , ("formal ordinal string", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) doc)
  , ("value ordinal missing", alter (valuePath ++ [Key "var"]) (dropKey "ord") doc)
  , ("fully qualified value decoy", alter (valuePath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) doc)
  , ("value has var and lit", alter valuePath (put "lit" (JObj [])) doc)
  , ("count has var and lit", alter countPath (put "lit" (JObj [])) doc)
  , ("value has extra field", alter valuePath (put "extra" (JBool True)) doc)
  , ("count outer extra key", alter countPath (put "extra" (JBool True)) doc)
  , ("empty value", alter valuePath (const (JObj [])) doc)
  , ("empty count", alter countPath (const (JObj [])) doc)
  , ("literal value refuses", alter valuePath (const (litInt "3")) doc)
  , ("int64 literal count refuses", alter countPath (const
      (JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int64"), ("value", JStr "3")])])) doc)
  , ("missing operation", alter bodyPath (dropKey "op") doc)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) doc)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var valueFormal])) doc)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var valueFormal, var countFormal, litInt "1"])) doc)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) doc)
  , ("one formal", alter rhsPath (put "args" (JArr [arg "int64" valueFormal])) doc)
  , ("three formals", alter rhsPath (put "args" (JArr (formals ++ [arg "int" (local "z" "2")]))) doc)
  , ("swapped value/count refuses", alter bodyPath (put "args" (JArr [var countFormal, var valueFormal])) doc)
  , ("swapped formal reps refuse", alter rhsPath (put "args" (JArr [arg "int" valueFormal, arg "int64" countFormal])) doc)
  , ("both int64 formals refuse", alter rhsPath (put "args" (JArr [arg "int64" valueFormal, arg "int64" countFormal])) doc)
  , ("both int formals refuse", alter rhsPath (put "args" (JArr [arg "int" valueFormal, arg "int" countFormal])) doc)
  , ("int value formal refuses", alter formalPath (put "reps" (JArr [JStr "int"])) doc)
  , ("int64 count formal refuses", alter countFormalPath (put "reps" (JArr [JStr "int64"])) doc)
  , ("same-formal var/var refuses", alter bodyPath (put "args" (JArr [var valueFormal, var valueFormal])) doc)
  , ("undeclared third var refuses", alter countPath (const (var (local "z" "2"))) doc)
  , ("capture", alter rhsPath (put "free" (JArr [valueFormal])) doc)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) doc)
  , ("missing update", alter rhsPath (dropKey "update") doc)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int64"])) doc)
  , ("zero-width value formal", alter formalPath (put "reps" (JArr [])) doc)
  , ("zero-width count formal", alter countFormalPath (put "reps" (JArr [])) doc)
  , ("missing return representation", alter rhsPath (dropKey "type_reps") doc)
  , ("missing op result representation", alter bodyPath (dropKey "result_reps") doc)
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") doc)
  , ("binder name differs", alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "other")) doc)
  , ("binder namespace differs", alter (bindingPath ++ [Key "binder", Key "id"]) (put "ns" (JStr "c")) doc)
  ]
  ++ [("operand identity " ++ name, alter (valuePath ++ [Key "var"]) (put name value) doc)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("value formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "word", "word64", "int32", "addr", "void"]]
  ++ [("count formal rep " ++ rep, alter countFormalPath (put "reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "word", "word64", "int64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "int", "word", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "int", "word", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) doc)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) doc)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) doc)
      | operation <- ["+#", "plusInt64#", "subInt64#", "timesInt64#", "negateInt64#", "int64ToInt#",
          "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
          "uncheckedShiftL64#", "uncheckedShiftRL64#", "uncheckedIShiftL64", "notI#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) doc)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("literal count " ++ show digits ++ " refuses",
        alter countPath (const (litInt digits)) doc)
      | digits <- ["64", "-1", "01", "", "-", "+1", "1.0", "1e2", "100", " 1", "1 "]]

-- The single projector admits exactly the three Int64# shift primops: every
-- other source op refuses on each lane's own document.
crossOpChecks :: [(String, Bool)]
crossOpChecks =
  [(name ++ " refuses " ++ other, refused (project (alter (bodyPath ++ [Key "op"]) (put "name" (JStr other)) doc)))
  | (name, _, _, project, doc) <- operations
  , other <- ["+#", "plusInt64#", "uncheckedIShiftL#", "uncheckedShiftL64#", "int64ToInt#"]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [ ("bank mapping " ++ show (x, y), refused
      (projectInt64ShiftPlan wantedL (method {msBankX = x, msBankY = y}) docHash sourceHash baseL))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)] ]
  ++ [("bad doc hash " ++ show hash, refused
        (projectInt64ShiftPlan wantedL method hash sourceHash baseL))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectInt64ShiftPlan wantedL method docHash "not-a-hash" baseL))
     ,("bad method name", refused (projectInt64ShiftPlan wantedL (method {msName = "bnotdigits"}) docHash sourceHash baseL))
     ,("bad owner shape", refused (projectInt64ShiftPlan wantedL (method {msOwner = "java/lang/Object"}) docHash sourceHash baseL))
     ,("unknown namespace", refused
        (projectInt64ShiftPlan (wantedL {wwNs = "c"}) method docHash sourceHash baseL))
     ,("empty wanted identity", refused
        (projectInt64ShiftPlan (wantedL {wwName = ""}) method docHash sourceHash baseL))
     ,("case diagnostic", containsRefusal "not a direct op"
        (projectL (alter bodyPath (put "e" (JStr "case")) baseL)))
     ,("out-of-range diagnostic names range",
        containsRefusal "outside0..63" (projectL (alter countPath (const (litInt "64")) baseL)))
     ,("literal diagnostic names exact formal",
        containsRefusal "exact formal" (projectL (alter countPath (const (var (local "z" "2"))) baseL)))
  ]

-- Raw decode and manually constructed typed plans are separate obligations.
-- v1/v1.1/v1.2 never gain l2i vocabulary; unknown+old-l2i plans refuse in
-- the historical unknown-op class at raw decode and at typed validation.
gateChecks :: [(String, Bool)]
gateChecks = concat [checks name project doc | (name, _, _, project, doc) <- operations]
  where
    checks name project doc = case project doc of
      Left _ -> [("gate prerequisites " ++ name, False)]
      Right plan ->
        let withGate gate value = value {pAdmission = (pAdmission value) {aGate = gate}}
            raw value = parseJson (encodePlan value) >>= decodePlan
            extraKeys = case parseJson (encodePlan plan) of
              Right value -> decodePlan (alter [Key "code", Index 14] (put "extra" (JBool True)) value)
              Left why -> Left why
        in [("v1.3 explicit " ++ name, aGate (pAdmission plan) == planGateV13 && roundTrip plan)
           ,("v1.3 emitter gate " ++ name, emitAdmissionV13 (pWorker plan) docHash sourceHash
               == Right (Admission (pWorker plan) docHash sourceHash planGateV13))
           ,("v1 typed l2i refusal " ++ name, refused (validatePlan (withGate planGate plan)))
           ,("v1 raw l2i unknown " ++ name, raw (withGate planGate plan) == Left "unknown op: l2i")
           ,("v1.1 typed l2i refusal " ++ name, refused (validatePlan (withGate planGateV11 plan)))
           ,("v1.1 raw l2i unknown " ++ name, raw (withGate planGateV11 plan) == Left "unknown op: l2i")
           ,("v1.2 typed l2i refusal " ++ name, refused (validatePlan (withGate planGateV12 plan)))
           ,("v1.2 raw l2i unknown " ++ name, raw (withGate planGateV12 plan) == Left "unknown op: l2i")
           ,("unknown typed refusal " ++ name, refused (validatePlan (withGate "native-plan-v9" plan)))
           ,("unknown raw l2i refusal " ++ name, raw (withGate "native-plan-v9" plan) == Left "unknown op: l2i")
           ,("extra op key refuses " ++ name, refused extraKeys)]

-- The adjacent triple is the ONLY admitted l2i shape: halves, uninitialized
-- count slots, mistyped stacks, and split conversions all refuse. The
-- literal lane's ldc_int/shift pair obeys the sibling 0..63 rule.
templateChecks :: [(String, Bool)]
templateChecks = concat [checks name physical project doc | (name, _, physical, project, doc) <- operations]
  where
    checks name physical project doc = case project doc of
      Left _ -> [("template prerequisites " ++ name, False)]
      Right plan ->
        let code = pCode plan
            withoutCountRead = filter (/= OLStore 4) code
            dropSecondBank = take 6 code ++ drop 11 code
            dropConv = filter (/= OL2I) code
            longCount = map (\op -> if op == OLLoad 4 then OLdcLong 9 else op) code
            splitBefore = take 13 code ++ [OLdcInt 0] ++ drop 13 code
            splitAfter = take 14 code ++ [OLdcInt 0] ++ drop 14 code
            labelAfter = take 14 code ++ [OLabel "mid" [0, 1, 2, 4, 6]] ++ drop 14 code
            badLit = expectedLiteral physical 64
        in [("count-half store refuses " ++ name, refused (validatePlan (plan {pCode = withoutCountRead})))
           ,("uninitialized count slot refuses " ++ name, refused (validatePlan (plan {pCode = dropSecondBank})))
           ,("missing conversion refuses " ++ name, refused (validatePlan (plan {pCode = dropConv})))
           ,("LONG count refuses " ++ name, refused (validatePlan (plan {pCode = longCount})))
           ,("interrupted count/load refuses " ++ name, refused (validatePlan (plan {pCode = splitBefore})))
           ,("interrupted conversion/shift refuses " ++ name, refused (validatePlan (plan {pCode = splitAfter})))
           ,("label-split conversion refuses " ++ name, refused (validatePlan (plan {pCode = labelAfter})))
           ,("overlapping slot refuses " ++ name, refused (validatePlan (plan
               {pSlots = pSlots plan ++ [SlotDecl 6 2 TyLong]})))
           ,("out-of-range ldc_int refuses " ++ name, refused (validatePlan (plan {pCode = badLit})))
           ,("physical is " ++ name ++ " only", physical `elem` [OLShl, OLShr, OLUShr])]

-- A small independent physical-traffic interpreter: Int64 performs JVM
-- signed shifts; logical shift sees Word64 bits. Expected values below use
-- unbounded Integer multiplication/division, never this interpreter.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

runPlan :: Plan -> Int64 -> Int64 -> Either String (Int64, Int64)
runPlan plan x n = go (pCode plan) [] [] (x, n)
  where
    go :: [Op] -> [Value] -> [(Int, Int64)] -> (Int64, Int64) -> Either String (Int64, Int64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt k : ops) stack locals bank = go ops (Small k : stack) locals bank
    go (OLALoad : ops) (Small 0 : BankValue : stack) locals bank = go ops (Wide (fst bank) : stack) locals bank
    go (OLALoad : ops) (Small 1 : BankValue : stack) locals bank = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide v : stack) locals bank =
      go ops stack ((slot, v) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just v -> go ops (Wide v : stack) locals bank
    go (OL2I : ops) (Wide v : stack) locals bank = go ops (Small (toInteger v) : stack) locals bank
    go (OLShl : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops (Wide (shiftL value (fromInteger count)) : stack) locals bank
    go (OLShr : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops (Wide (shiftR value (fromInteger count)) : stack) locals bank
    go (OLUShr : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops
          (Wide (fromIntegral (shiftR (fromIntegral value :: Word64) (fromInteger count))) : stack) locals bank
    go (OLAStore : ops) (Wide v : Small 0 : BankValue : stack) locals (_, yBank) = go ops stack locals (v, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

edgeInputs :: [Int64]
edgeInputs = [0, 1, 2, 3, 7, -1, -2, maxBound, minBound, minBound + 1,
  -6148914691236517206, 6148914691236517205, 81985529216486895, -81985529216486896]

-- Independent unbounded-Integer reference: reduce mod 2^64, then interpret
-- as signed; arithmetic right shift is floor division, logical right shift
-- divides the unsigned image. Counts outside 0..63 are GHC-undefined: no
-- oracle result.
reference :: String -> Integer -> Integer -> Either String Integer
reference name value count
  | count < 0 || count > 63 = Left "undefined GHC count: no oracle result"
  | otherwise = case name of
      "uncheckedIShiftL64#" -> Right (signed (value * 2 ^ count))
      "uncheckedIShiftRA64#" -> Right (value `div` (2 ^ count))
      "uncheckedIShiftRL64#" -> Right (signed ((value `mod` 18446744073709551616) `div` (2 ^ count)))
      _ -> Left "unknown original shift"
  where
    signed number = (number + 9223372036854775808) `mod` 18446744073709551616 - 9223372036854775808

modelChecks :: [(String, Bool)]
modelChecks =
  [("shift model " ++ name ++ " count " ++ show count ++ " input " ++ show x,
    accepted project doc (\plan ->
      case reference name (toInteger x) count of
        Right expected -> runPlan plan x (fromInteger count) == Right (fromInteger expected, fromInteger count)
        Left _ -> False))
  | (name, _, _, project, doc) <- operations, count <- [0, 1, 3, 31, 32, 63], x <- edgeInputs]
  ++ [("literal model " ++ name ++ " count " ++ count, accepted (projectFor name)
        (litDoc worker name count) (\plan ->
          case reference name (toInteger x) (read count) of
            Right expected -> runPlan plan x 7 == Right (fromInteger expected, 7)
            Left _ -> False))
      | (name, worker, x, count) <- litCases]
  ++ [("no oracle for count " ++ show count ++ " " ++ name, reference name 7 count == Left "undefined GHC count: no oracle result")
      | (name, _, _, _, _) <- operations, count <- [64, -1]]
  where
    projectFor "uncheckedIShiftL64#" = projectL
    projectFor "uncheckedIShiftRA64#" = projectRA
    projectFor _ = projectRL
    litCases =
      [ ("uncheckedIShiftL64#", "rawDynShiftL64", maxBound, "63")
      , ("uncheckedIShiftRA64#", "rawDynShiftRA64", minBound, "63")
      , ("uncheckedIShiftRL64#", "rawDynShiftRL64", -1, "1")
      , ("uncheckedIShiftL64#", "rawDynShiftL64", 1, "0")
      ]

main :: IO ()
main = do
  let negativeChecks =
        [(opName ++ ": " ++ label, refused (project d))
        | (opName, _, _, project, laneDoc) <- operations
        , (label, d) <- negativeDocuments laneDoc]
      checks = positiveChecks ++ negativeChecks ++ parameterChecks ++ crossOpChecks
        ++ gateChecks ++ templateChecks ++ modelChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Int64ShiftCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
