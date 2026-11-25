-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused Word8#/Word16#/Word32# complement source/physical-plan tests.
-- Synthetic unit documents are NOT captured frontend output or native
-- differential evidence. Caller full document/hash/target preconditions stay.
-- Actual direct fixture capture and native/planned-JAR execution are UNRUN.
-- The emitted XOR-against-mask fragment is interpreted with Data.Bits;
-- expectations use independent Integer subtraction from the per-width mask,
-- never a stored stdout oracle.
-- Strict build: pinned GHC -Wall -Werror, base, existing family/module paths.
module Main (main) where

import Data.Bits (xor)
import SizedWordComplement (projectSizedWordComplementPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmission)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- Worker name, primop name, rep name, per-width mask.
rows :: [(String, String, String, Integer)]
rows =
  [ ("rawNotWord8", "notWord8#", "word8", 255)
  , ("rawNotWord16", "notWord16#", "word16", 65535)
  , ("rawNotWord32", "notWord32#", "word32", 4294967295)
  ]

widthBits :: String -> Int
widthBits "word8" = 8
widthBits "word16" = 16
widthBits _ = 32

wantedFor :: String -> WantedWorker
wantedFor workerName = WantedWorker "main" "Main" workerName "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]

globalFor :: String -> JVal
globalFor workerName = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr workerName), ("ns", JStr "v"), ("unit", JStr "main")]

argumentFor :: String -> JVal
argumentFor rep = JObj [("id", local), ("reps", JArr [JStr rep])]

operationFor :: String -> String -> JVal
operationFor rep opName = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr opName)]),
  ("result_reps", JArr [JStr rep])]

entryFor :: String -> String -> String -> JVal
entryFor workerName rep opName = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalFor workerName), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argumentFor rep]),
      ("body", operationFor rep opName), ("type_reps", JArr [JStr rep])])]

baseFor :: (String, String, String, Integer) -> JVal
baseFor (workerName, opName, rep, _) = JObj [("bindings", JArr [entryFor workerName rep opName])]

base :: JVal
base = baseFor ("rawNotWord8", "notWord8#", "word8", 255)

data Step = Key String | Index Int

-- A wrong mutation path leaves the admitted fixture unchanged, causing its
-- refusal assertion to fail rather than silently manufacturing a negative.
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

projectFor :: String -> JVal -> Either String Plan
projectFor workerName = projectSizedWordComplementPlan (wantedFor workerName) method docHash sourceHash

project :: JVal -> Either String Plan
project = projectFor "rawNotWord8"

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

acceptedFor :: String -> JVal -> (Plan -> Bool) -> Bool
acceptedFor workerName doc predicate = case projectFor workerName doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted = acceptedFor "rawNotWord8"

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

-- Exact unary ABI per width: bank-0 read into slot 2, XOR against the
-- per-width mask into slot 4, bank-0 write-back, explicit RETURN. No bank 1
-- traffic and no fictitious second formal.
expectedCode :: Integer -> [Op]
expectedCode mask =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLdcLong mask, OLXor, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [(name ++ " exact 17-op unary method", acceptedFor workerName (baseFor row)
      (\plan -> pCode plan == expectedCode mask && length (pCode plan) == 17))
  |   row@(workerName, name, _, mask) <- rows]
  ++ [(name ++ " physical slots and reserved ABI", acceptedFor workerName (baseFor row)
        (\plan -> pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
          && pReserved plan == exactReserved))
      |   row@(workerName, name, _, _) <- rows]
  ++ [(name ++ " source target and v1.1 admission", acceptedFor workerName (baseFor row)
        (\plan -> pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pWorker plan == WorkerIdent "main" "Main" workerName "v"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11))
      |   row@(workerName, name, _, _) <- rows]
  ++ [("encode decode validate " ++ name, acceptedFor workerName (baseFor row) roundTrip)
      |   row@(workerName, name, _, _) <- rows]
  ++ [ ("key order is irrelevant", accepted (reverseObjects base) roundTrip)
     , ("bind group selection", accepted (JObj [("bindings", JArr
         [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entryFor "rawNotWord8" "word8" "notWord8#"])])]]) roundTrip)
     , ("consistent renamed local", accepted (changeLocal "name" (JStr "renamed")) roundTrip)
     , ("bounded local ordinal", accepted (changeLocal "ord" (JNum "2147483647")) roundTrip)
     , ("internal global ordinal selectable", accepted
         (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     , ("unused second bank field is inert", case projectSizedWordComplementPlan
         (wantedFor "rawNotWord8") (method {msBankY = 5}) docHash sourceHash base of
           Right plan -> validatePlan plan == Right () && roundTrip plan
           Left _ -> False)
     ]
  where
    changeLocal key value =
      alter (formalPath ++ [Key "id"]) (put key value)
        (alter (operandPath ++ [Key "var"]) (put key value) base)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Interpret the emitted XOR-against-mask fragment with unbounded Integer
-- arithmetic. Expected values subtract from the per-width mask instead,
-- never using the emitted xor or any Haskell/Java oracle.
modelResult :: Plan -> Integer -> Either String Integer
modelResult plan input = case drop 6 (pCode plan) of
  OLLoad 2 : OLdcLong mask : OLXor : OLStore 4 : _ ->
    Right ((mask `xor` input) `mod` (mask + 1))
  _ -> Left "unexpected complement xor fragment"

modelInputsFor :: String -> Integer -> [Integer]
modelInputsFor rep mask =
  [0, 1, mask, 2, 7, mask - 1]
    ++ concat [[2 ^ bit, 2 ^ bit - 1] | bit <- [0 .. widthBits rep - 1]]

modelChecks :: [(String, Bool)]
modelChecks =
  [("independent " ++ rep ++ " complement model " ++ show input,
      acceptedFor workerName (baseFor row) (\plan ->
        modelResult plan input == Right ((mask - input) `mod` (mask + 1))))
  |   row@(workerName, _, rep, mask) <- rows, input <- modelInputsFor rep mask]
  ++ [("complement is an involution " ++ rep ++ " " ++ show input,
      acceptedFor workerName (baseFor row) (\plan ->
        (modelResult plan input >>= modelResult plan) == Right input))
     |   row@(workerName, _, rep, mask) <- rows, input <- [0, 1, mask, mask `div` 2]]
  ++ [("mask mutation is discriminated " ++ rep,
        acceptedFor workerName (baseFor row) (\plan ->
          let wrong = plan {pCode = map (\op -> if op == OLdcLong mask then OLdcLong 0 else op) (pCode plan)}
          in modelResult wrong 0 /= Right mask))
      |   row@(workerName, _, rep, mask) <- rows]
  ++ [("xor-to-and mutation is discriminated " ++ rep,
        acceptedFor workerName (baseFor row) (\plan ->
          let wrong = plan {pCode = map (\op -> if op == OLXor then OLAnd else op) (pCode plan)}
          in modelResult wrong 1 /= Right (mask - 1)))
      |   row@(workerName, _, rep, mask) <- rows]

-- Every operation binds all four rep locations to its own table row.
-- Changing every rep consistently still cannot turn the original op into
-- another width or another family member; this is not an externally
-- chosen width or opcode.
widthChecks :: [(String, Bool)]
widthChecks =
  [("row-bound rep " ++ name ++ " " ++ show path ++ " " ++ rep,
      refused (projectFor workerName (alter path (put key (JArr [JStr rep])) (baseFor row))))
  |   row@(workerName, name, sourceRep, _) <- rows
  , (path, key) <- [(formalPath, "reps"), (rhsPath, "type_reps"), (bodyPath, "result_reps")]
  , rep <- ["int8", "int16", "int32", "word", "int", "word64", "float", "lifted", "void",
      otherRep sourceRep]]
  ++ [("consistent other-width relabel refuses " ++ name,
        refused (projectFor workerName (relabel (otherRep sourceRep) (baseFor row))))
      |   row@(workerName, name, sourceRep, _) <- rows]
  ++ [("literal operand refuses " ++ name, refused (projectFor workerName
        (alter operandPath (const (JObj [("lit", JObj [("l", JStr "number"),
          ("type", JStr sourceRep), ("value", JStr "1")])])) (baseFor row))))
      |   row@(workerName, name, sourceRep, _) <- rows]
  ++ [("capture refuses " ++ name, refused (projectFor workerName
        (alter rhsPath (put "free" (JArr [local])) (baseFor row))))
      |   row@(workerName, name, _, _) <- rows]
  ++ [("update refuses " ++ name, refused (projectFor workerName
        (alter rhsPath (put "update" (JStr "updatable")) (baseFor row))))
      |   row@(workerName, name, _, _) <- rows]
  ++ [("nested body refuses " ++ name, refused (projectFor workerName
        (alter bodyPath (put "e" (JStr "case")) (baseFor row))))
      |   row@(workerName, name, _, _) <- rows]
  where
    otherRep "word8" = "word16"
    otherRep "word16" = "word32"
    otherRep _ = "word8"
    relabel rep = alter formalPath (put "reps" (JArr [JStr rep]))
      . alter rhsPath (put "type_reps" (JArr [JStr rep]))
      . alter bodyPath (put "result_reps" (JArr [JStr rep]))

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("non-object document", JNull)
  , ("missing binding", JObj [("bindings", JArr [])])
  , ("non-array bindings", JObj [("bindings", entryFor "rawNotWord8" "word8" "notWord8#")])
  , ("nested binding is not top level", JObj [("bindings", JArr [JObj [("body", entryFor "rawNotWord8" "word8" "notWord8#")]])])
  , ("ambiguous binding", JObj [("bindings", JArr
      [entryFor "rawNotWord8" "word8" "notWord8#", entryFor "rawNotWord8" "word8" "notWord8#"])])
  , ("different ordinals still ambiguous selector", JObj [("bindings", JArr
      [entryFor "rawNotWord8" "word8" "notWord8#", alter [Key "binder", Key "id"] (put "ord" (JNum "1")) (entryFor "rawNotWord8" "word8" "notWord8#")])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate formal identity", alter formalPath (duplicate "id" local) base)
  , ("missing formal reps", alter formalPath (dropKey "reps") base)
  , ("duplicate formal reps", alter formalPath (duplicate "reps" (JArr [JStr "word8"])) base)
  , ("duplicate operand identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("no formal", alter rhsPath (put "args" (JArr [])) base)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argumentFor "word8", argumentFor "word8"])) base)
  , ("capture", alter rhsPath (put "free" (JArr [local])) base)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "word8", JStr "word8"])) base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "word8", JStr "word8"])) base)
  , ("no op operand", alter bodyPath (put "args" (JArr [])) base)
  , ("two op operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) base)
  , ("literal operand", alter operandPath (const literalZero) base)
  , ("malformed literal is still not a formal", alter operandPath
      (const (JObj [("lit", JObj [("value", JNum "-1")])])) base)
  , ("literal and variable", alter operandPath (put "lit" (JObj [])) base)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) base)
  , ("operand missing ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "notWord8#")) base)
  , ("foreign op", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word8"])) base)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) base)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) base)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update mode " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word16", "word32", "word64", "int8", "addr", "void"]]
  ++ [("return rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "int64", "addr", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "int64", "addr", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("unrelated primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["plusWord8#", "subWord8#", "timesWord8#", "andWord8#", "orWord8#", "xorWord8#",
          "narrow8Word#", "wordToWord8#", "notWord16#", "notWord32#", "not#", "not64#",
          "and#", "or#", "xor#", "plusWord16#", "andWord16#", "plusWord32#",
          "negateWord8#", "intToWord8#", "uncheckedShiftLWord8#", "ltWord8#"]]
  ++ [("operand identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) base)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"),
          ("parent", JStr "other")]]
  ++ [("wanted identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) base)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [("formal ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) base)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  where
    literalZero = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "word8"), ("value", JStr "0")])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("method name " ++ show name, refused (projectSizedWordComplementPlan (wantedFor "rawNotWord8") (method {msName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "bnotdigits", "b 1", "b1\n"]]
  ++ [("nonzero argument bank " ++ show bank, refused
        (projectSizedWordComplementPlan (wantedFor "rawNotWord8") (method {msBankX = bank}) docHash sourceHash base))
      | bank <- [-1, 1, 2, 2147483648]]
  ++ [("bad owner", refused (projectSizedWordComplementPlan (wantedFor "rawNotWord8") (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("empty identity", refused (projectSizedWordComplementPlan (wantedFor "") method docHash sourceHash base))
     ,("wrong namespace", refused (projectSizedWordComplementPlan (wantedFor "rawNotWord8") {wwNs = "d"} method docHash sourceHash base))
     ,("bad source hash", refused (projectSizedWordComplementPlan (wantedFor "rawNotWord8") method docHash "bad" base))]
  ++ [("bad document hash " ++ show hash, refused (projectSizedWordComplementPlan (wantedFor "rawNotWord8") method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisite", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , ("split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , ("upper-half load refuses", refused (validatePlan (plan
        {pCode = map (\op -> if op == OLLoad 2 then OLLoad 3 else op) (pCode plan)})))
    , ("uninitialized argument refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , ("slot cap refuses", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , ("instruction cap refuses", refused (validatePlan (plan
        {pCode = pCode plan ++ replicate limitMaxInstructions (OLdcLong 0)})))
    , ("bank zero prologue is explicit", take 6 (pCode plan) ==
        [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2])
    ]

-- Preserve the exact per-gate distinction at BOTH raw decode and typed use;
-- manually changing only the gate cannot turn a v1 plan into complement
-- support, and a v1-gate-carrying complement plan refuses loudly.
gateChecks :: [(String, Bool)]
gateChecks = case project base of
  Left _ -> [("gate prerequisites", False)]
  Right plan ->
    let withGate gate = plan {pAdmission = (pAdmission plan) {aGate = gate}}
        decode = parseJson . encodePlan
    in [("v1.1 explicit gate", aGate (pAdmission plan) == planGateV11 && roundTrip plan)
       ,("v1 typed refusal", refused (validatePlan (withGate planGate)))
       ,("v1 raw unknown op", (decode (withGate planGate) >>= decodePlan) == Left "unknown op: lxor")
       ,("future typed refusal", refused (validatePlan (withGate "native-plan-v2")))
       ,("future raw unknown op", (decode (withGate "native-plan-v2") >>= decodePlan) == Left "unknown op: lxor")
       ,("old-only v1.1 retained", let oldOnly = plan {pCode = map (\instruction -> if instruction == OLXor then OLAdd else instruction) (pCode plan)}
          in validatePlan oldOnly == Right () && roundTrip oldOnly && aGate (pAdmission oldOnly) == planGateV11)
       ,("old admission emitter remains v1", emitAdmission worker docHash sourceHash
          == Right (Admission worker docHash sourceHash planGate))
       ]
  where
    worker = WorkerIdent "main" "Main" "rawNotWord8" "v"

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks ++ widthChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ gateChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("SizedWordComplementCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
