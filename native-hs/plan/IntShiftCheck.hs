-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Int# dynamic-count shift v1.3 source/physical-plan controls.
-- Synthetic models are not captured frontend output or a native oracle;
-- full original document validation/hash/actual target binding is caller-owned.
-- Fresh fixture two-formal original-op capture and native/JAR are UNRUN.
-- Int64/Word64 physical shifts are checked by independent Integer arithmetic.
-- Strict build: pinned GHC -Wall -Werror, base, existing module import paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Word (Word64)
import Data.Int (Int64)
import Data.List (isInfixOf)
import IntArithmetic (projectArithmeticPlan)
import IntShift (projectDynShiftLIntPlan, projectDynShiftRAIntPlan, projectDynShiftRLIntPlan)
import IntShiftLiteral (projectIntShiftLiteralPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanLower (emitAdmissionV13)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawDynShiftL" "v"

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

first, second :: JVal
first = local "x" "0"
second = local "n" "1"

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

entry :: String -> String -> [JVal] -> [JVal] -> JVal
entry worker operation formals operands = JObj
  [("binder", JObj [("exported", JBool True)
    ,("id", JObj [("entity", JStr "binding"), ("module", JStr "Main"),
      ("name", JStr worker), ("ns", JStr "v"), ("unit", JStr "main")])
    ,("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr formals), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> String -> [JVal] -> [JVal] -> JVal
document worker operation formals operands =
  JObj [("bindings", JArr [entry worker operation formals operands])]

base :: JVal
base = document "rawDynShiftL" "uncheckedIShiftL#" [arg first, arg second] [var first, var second]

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
valuePath = bodyPath ++ [Key "args", Index 0]
countPath = bodyPath ++ [Key "args", Index 1]

projectL, projectRA, projectRL :: JVal -> Either String Plan
projectL = projectDynShiftLIntPlan wanted method docHash sourceHash
projectRA = projectDynShiftRAIntPlan wantedRA method docHash sourceHash
  where wantedRA = wanted {wwName = "rawDynShiftRA"}
projectRL = projectDynShiftRLIntPlan wantedRL method docHash sourceHash
  where wantedRL = wanted {wwName = "rawDynShiftRL"}

docRA, docRL :: JVal
docRA = document "rawDynShiftRA" "uncheckedIShiftRA#" [arg first, arg second] [var first, var second]
docRL = document "rawDynShiftRL" "uncheckedIShiftRL#" [arg first, arg second] [var first, var second]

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
-- shift triple, cat-2 slot6 result, single bank0 write and explicit RETURN2.
expectedCode :: Op -> [Op]
expectedCode operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OLLoad 2, OLLoad 4, OL2I, operation, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn
  ]

operations :: [(String, Op, JVal -> Either String Plan, JVal)]
operations =
  [ ("uncheckedIShiftL#", OLShl, projectL, base)
  , ("uncheckedIShiftRA#", OLShr, projectRA, docRA)
  , ("uncheckedIShiftRL#", OLUShr, projectRL, docRL)
  ]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks operations
  where
    checks (name, physical, project, doc) =
      [ ("physical " ++ name ++ " dynamic count",
        accepted project doc (\plan ->
          pCode plan == expectedCode physical
            && length (pCode plan) == 23 && roundTrip plan))
      , (name ++ " slots admission and bindings",
        accepted project doc (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
            && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
            && pMethod plan == method
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV13))
      , (name ++ " gate is v1.3", case project doc of
          Right plan -> aGate (pAdmission plan) == planGateV13
          Left _ -> False)
      , (name ++ " key order irrelevant", accepted project (reverseObjects doc) roundTrip)
      , (name ++ " consistent renamed formals",
        accepted project (renameFormals doc) roundTrip)
      ]

renameFormals :: JVal -> JVal
renameFormals doc =
  alter (formalPath ++ [Key "id"]) (const (local "a" "3"))
    (alter (valuePath ++ [Key "var"]) (const (local "a" "3"))
      (alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "b" "5"))
        (alter (countPath ++ [Key "var"]) (const (local "b" "5")) doc)))

negativeDocuments :: JVal -> [(String, JVal)]
negativeDocuments doc =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("duplicate document key", duplicate "bindings" (JArr []) doc)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) doc)
  , ("duplicate identity field", alter (valuePath ++ [Key "var"]) (duplicate "name" (JStr "x")) doc)
  , ("unknown identity field", alter (valuePath ++ [Key "var"]) (put "parent" (JStr "decoy")) doc)
  , ("duplicate formal identities", alter rhsPath (put "args" (JArr [arg first, arg first])) doc)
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
  , ("missing operation", alter bodyPath (dropKey "op") doc)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) doc)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) doc)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) doc)
  , ("zero formals", alter rhsPath (put "args" (JArr [])) doc)
  , ("one formal", alter rhsPath (put "args" (JArr [arg first])) doc)
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "2")])) doc)
  , ("literal count refuses", alter countPath (const (lit "3")) doc)
  , ("literal value refuses", alter valuePath (const (lit "3")) doc)
  , ("both literals refuse", alter bodyPath (put "args" (JArr [lit "0", lit "3"])) doc)
  , ("swapped value/count refuses", alter bodyPath (put "args" (JArr [var second, var first])) doc)
  , ("same-formal var/var refuses", alter bodyPath (put "args" (JArr [var first, var first])) doc)
  , ("undeclared third var refuses", alter countPath (const (var (local "z" "2"))) doc)
  , ("capture", alter rhsPath (put "free" (JArr [first])) doc)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) doc)
  , ("missing update", alter rhsPath (dropKey "update") doc)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int"])) doc)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) doc)
  , ("missing return representation", alter rhsPath (dropKey "type_reps") doc)
  , ("missing op result representation", alter bodyPath (dropKey "result_reps") doc)
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") doc)
  , ("binder name differs", alter (bindingPath ++ [Key "binder", Key "id"]) (put "name" (JStr "other")) doc)
  , ("binder namespace differs", alter (bindingPath ++ [Key "binder", Key "id"]) (put "ns" (JStr "c")) doc)
  ]
  ++ [("operand identity " ++ name, alter (valuePath ++ [Key "var"]) (put name value) doc)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "word", "int8", "int32", "int64", "word64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) doc)
      | rep <- ["lifted", "word", "int64", "word64", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) doc)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) doc)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) doc)
      | operation <- ["+#", "-#", "*#", "andI#", "orI#", "xorI#", "uncheckedShiftL#", "uncheckedShiftRL#",
          "uncheckedIShiftL64#", "uncheckedIShiftRA64#", "uncheckedIShiftRL64#", "int64ToInt#", "notI#", "negateInt#",
          "uncheckedShiftLInt8#", "uncheckedShiftRAInt8#", "uncheckedShiftRLInt8#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) doc)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]

-- Each projector admits ONLY its exact primop: rewrite each lane's own
-- selectable document to the other two operation names (selection still
-- succeeds, so refusal proves the op gate) and require refusal.
crossOpChecks :: [(String, Bool)]
crossOpChecks =
  [(name ++ " refuses " ++ other, refused (project (alter (bodyPath ++ [Key "op"]) (put "name" (JStr other)) doc)))
  | (name, _, project, doc) <- operations
  , other <- filter (/= name) ["uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("bad method name " ++ show name, refused
      (projectL' (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "b1x"]]
  ++ [("bad owner " ++ show owner, refused
        (projectL' (method {mOwner = owner}) docHash sourceHash base))
     | owner <- ["", "java/lang/Object", "hs/main.Main"]]
  ++ [("bad doc hash " ++ show hash, refused
        (projectL' method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectL' method docHash "not-a-hash" base))
     ,("unknown namespace", refused
        (projectDynShiftLIntPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused
        (projectDynShiftLIntPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op"
        (projectL (alter bodyPath (put "e" (JStr "case")) base)))
     ,("literal diagnostic names formal var",
        containsRefusal "formal var" (projectL (alter countPath (const (lit "3")) base)))]
  where
    projectL' = projectDynShiftLIntPlan wanted

-- Raw decode and manually constructed typed plans are separate obligations.
-- v1/v1.1/v1.2 never gain l2i vocabulary; unknown+old-l2i plans refuse in
-- the historical unknown-op class at raw decode and at typed validation.
gateChecks :: [(String, Bool)]
gateChecks = concat [checks name physical project doc | (name, physical, project, doc) <- operations]
  where
    checks name _ project doc = case project doc of
      Left _ -> [("gate prerequisites " ++ name, False)]
      Right plan ->
        let withGate gate value = value {pAdmission = (pAdmission value) {aGate = gate}}
            raw value = parseJson (encodePlan value) >>= decodePlan
            extraKeys = case parseJson (encodePlan plan) of
              Right value -> decodePlan (alter [Key "code", Index 12] (put "extra" (JBool True)) value)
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
-- count slots, mistyped stacks, and split conversions all refuse.
templateChecks :: [(String, Bool)]
templateChecks = concat [checks name physical project doc | (name, physical, project, doc) <- operations]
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
        in [("count-half store refuses " ++ name, refused (validatePlan (plan {pCode = withoutCountRead})))
           ,("uninitialized count slot refuses " ++ name, refused (validatePlan (plan {pCode = dropSecondBank})))
           ,("missing conversion refuses " ++ name, refused (validatePlan (plan {pCode = dropConv})))
           ,("LONG count refuses " ++ name, refused (validatePlan (plan {pCode = longCount})))
           ,("interrupted count/load refuses " ++ name, refused (validatePlan (plan {pCode = splitBefore})))
           ,("interrupted conversion/shift refuses " ++ name, refused (validatePlan (plan {pCode = splitAfter})))
           ,("label-split conversion refuses " ++ name, refused (validatePlan (plan {pCode = labelAfter})))
           ,("overlapping slot refuses " ++ name, refused (validatePlan (plan
               {pSlots = pSlots plan ++ [SlotDecl 6 2 TyLong]})))
           ,("physical is " ++ name ++ " only", physical `elem` [OLShl, OLShr, OLUShr])]

-- The unchanged literal 0..63 form stays admitted under v1.3; its range rule
-- is untouched, and the one-formal literal projector and these two-formal
-- projectors refuse each other's documents.
literalBoundaryChecks :: [(String, Bool)]
literalBoundaryChecks = concat [checks name physical project doc | (name, physical, project, doc) <- operations]
  where
    checks name physical project doc = case project doc of
      Left _ -> [("literal boundary prerequisites " ++ name, False)]
      Right plan ->
        let litCode =
              [ OLabel "entry" [0, 1]
              , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
              , OLLoad 2, OLdcInt 3, physical, OLStore 4
              , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
              ]
            litPlan = plan
              { pSlots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
              , pCode = litCode
              }
            badLit = litPlan
              { pCode = map (\op -> if op == OLdcInt 3 then OLdcInt 64 else op) litCode }
            litDoc = document "rawDynShiftL" name [arg first] [var first, lit "3"]
        in [("literal form retained under v1.3 " ++ name,
              validatePlan litPlan == Right () && roundTrip litPlan)
           ,("literal out-of-range refuses under v1.3 " ++ name, refused (validatePlan badLit))
           ,("literal projector refuses dynamic doc " ++ name, refused
               (projectIntShiftLiteralPlan litWanted method docHash sourceHash doc))
           ,("dynamic projector refuses literal doc " ++ name, refused (project litDoc))]
    litWanted = WantedWorker "main" "Main" "rawDynShiftL" "v"

-- Older source lanes stay disjoint from dynamic shifts. Parent route counts
-- are not an oracle; these are direct old APIs over the same full bindings.
crossLaneChecks :: [(String, Bool)]
crossLaneChecks =
  [("v1.3 emitter is not v1", emitAdmissionV13 worker docHash sourceHash
      /= Right (Admission worker docHash sourceHash planGate))]
  ++ concatMap checksDoc operations
  where
    worker = WorkerIdent "main" "Main" "rawDynShiftL" "v"
    checksDoc (name, _, _, doc) =
      let lane = wanted {wwName = laneWorker name}
      in [ (name ++ ": MVP refuses dynamic doc",
              refused (projectMvpWorker lane binaryMethod docHash sourceHash doc))
         , (name ++ ": Arithmetic refuses dynamic doc",
              refused (projectArithmeticPlan lane binaryMethod docHash sourceHash doc))
         ]
    laneWorker "uncheckedIShiftL#" = "rawDynShiftL"
    laneWorker "uncheckedIShiftRA#" = "rawDynShiftRA"
    laneWorker _ = "rawDynShiftRL"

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

reference :: String -> Integer -> Integer -> Either String Integer
reference name value count
  | count < 0 || count > 63 = Left "undefined GHC count: no oracle result"
  | otherwise = case name of
      "uncheckedIShiftL#" -> Right (signed (value * 2 ^ count))
      "uncheckedIShiftRA#" -> Right (value `div` (2 ^ count))
      "uncheckedIShiftRL#" -> Right (signed ((value `mod` 18446744073709551616) `div` (2 ^ count)))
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
  | (name, _, project, doc) <- operations, count <- [0, 1, 3, 31, 32, 63], x <- edgeInputs]

main :: IO ()
main = do
  let negativeChecks =
        [(opName ++ ": " ++ label, refused (project d))
        | (opName, _, project, laneDoc) <- operations
        , (label, d) <- negativeDocuments laneDoc]
      checks = positiveChecks ++ negativeChecks ++ parameterChecks ++ crossOpChecks
        ++ gateChecks ++ templateChecks ++ literalBoundaryChecks ++ crossLaneChecks ++ modelChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("IntShiftCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure

