-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused original Int# narrowing (8/16/32-bit) jvm64 source/physical-bank checks.
-- Synthetic documents below are unit models, not frontend captures or native
-- oracles. Full document validation and established source/document hashes
-- belong to the caller. Fresh original-op fixture capture and native/JAR
-- remain owed. Strict build: pinned GHC -Wall -Werror, base only, existing
-- project -i paths.
module Main (main) where

import Data.Bits (shiftL, shiftR)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List (nub)
import Data.Word (Word64)
import EqualProject (projectEqualWorker)
import IntNarrow (projectNarrow16IntPlan, projectNarrow32IntPlan, projectNarrow8IntPlan)
import IntToInt64 (projectIntToInt64Plan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- One lane per original narrow primop: sign-extension of the low N bits via
-- @(x << K)@ then arithmetic @>> K@ with K = 64 - N on the LONG carrier.
data Lane = Lane
  { laneOp :: String
  , laneWorker :: String
  , laneShift :: Integer
  , laneProject :: WantedWorker -> MethodRef -> String -> String -> JVal -> Either String Plan
  , laneRef :: Word64 -> Integer
  , laneModel :: Word64 -> Integer
  }

signExtend :: Word64 -> Integer -> Integer
signExtend bits width =
  let modulus = 2 ^ width
      low = toInteger bits `mod` modulus
  in if low >= modulus `div` 2 then low - modulus else low

lanes :: [Lane]
lanes =
  [ Lane "narrow8Int#" "rawNarrow8Int" 56 projectNarrow8IntPlan
      (`signExtend` 8) (\bits -> toInteger (fromIntegral (fromIntegral bits :: Int8) :: Int64))
  , Lane "narrow16Int#" "rawNarrow16Int" 48 projectNarrow16IntPlan
      (`signExtend` 16) (\bits -> toInteger (fromIntegral (fromIntegral bits :: Int16) :: Int64))
  , Lane "narrow32Int#" "rawNarrow32Int" 32 projectNarrow32IntPlan
      (`signExtend` 32) (\bits -> toInteger (fromIntegral (fromIntegral bits :: Int32) :: Int64))
  ]

wanted :: Lane -> WantedWorker
wanted lane = WantedWorker "main" "Main" (laneWorker lane) "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]

global, argument, operation, entry, base :: Lane -> JVal
global lane = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr (laneWorker lane)), ("ns", JStr "v"), ("unit", JStr "main")]
argument _ = JObj [("id", local), ("reps", JArr [JStr "int"])]
operation lane = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr (laneOp lane))]),
  ("result_reps", JArr [JStr "int"])]
entry lane = JObj
  [("binder", JObj [("exported", JBool True), ("id", global lane), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument lane]),
      ("body", operation lane), ("type_reps", JArr [JStr "int"])])]
base lane = JObj [("bindings", JArr [entry lane])]

data Step = Key String | Index Int

-- A wrong path leaves the positive model unchanged, so the negative fails.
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

project :: Lane -> JVal -> Either String Plan
project lane = laneProject lane (wanted lane) method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: Lane -> JVal -> (Plan -> Bool) -> Bool
accepted lane doc predicate = case project lane doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

expectedCode :: Lane -> [Op]
expectedCode lane =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLLoad 2, OLdcInt shift, OLShl, OLdcInt shift, OLShr, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]
  where shift = laneShift lane

positiveChecks :: Lane -> [(String, Bool)]
positiveChecks lane =
  [ (laneOp lane ++ " exact 19-op double shift, two own counts", accepts original (\plan ->
      pCode plan == expectedCode lane && length (pCode plan) == 19))
  , (laneOp lane ++ " physical slots and reserved ABI", accepts original (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved plan == exactReserved))
  , (laneOp lane ++ " source document target and admission bindings", accepts original (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" (laneWorker lane) "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12))
  , (laneOp lane ++ " encode decode validate", accepts original roundTrip)
  , (laneOp lane ++ " key order irrelevant", accepts (reverseObjects original) roundTrip)
  , (laneOp lane ++ " nonrecursive top bind group", accepts (group False) roundTrip)
  , (laneOp lane ++ " recursive top bind group", accepts (group True) roundTrip)
  , (laneOp lane ++ " consistent renamed local", accepts (changeLocal "name" (JStr "renamed")) roundTrip)
  , (laneOp lane ++ " largest local ordinal", accepts (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , (laneOp lane ++ " method label zero", acceptedMethod "b0")
  , (laneOp lane ++ " method label int32 maximum", acceptedMethod "b2147483647")
  , (laneOp lane ++ " valid global ordinal with unique selection", accepts
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) original) roundTrip)
  ]
  where
    original = base lane
    acceptedMethod name =
      case laneProject lane (wanted lane) (method {mName = name}) docHash sourceHash original of
        Right plan -> mName (pMethod plan) == name && roundTrip plan
        Left _ -> False
    accepts = accepted lane
    group recursive = JObj [("bindings", JArr [JObj [("kind", JStr "bind"),
      ("rec", JBool recursive), ("binds", JArr [entry lane])]])]
    changeLocal key value = alter (formalPath ++ [Key "id"]) (put key value)
      (alter (operandPath ++ [Key "var"]) (put key value) original)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- An independent interpreter of the exact physical traffic: Int64 performs
-- JVM signed shifts (lshl then arithmetic lshr). Bank1's sentinel must
-- survive, and IRETURN must consume explicit RETURN2.
data Value = FiberValue | BankValue | Small Integer | Wide Int64
  deriving (Eq, Show)

sentinel :: Int64
sentinel = 0x76543210fedcba98

runPlan :: Plan -> Int64 -> Either String (Int64, Int64)
runPlan plan x = go (pCode plan) [] [] (x, sentinel)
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
    go (OLShr : ops) (Small count : Wide value : stack) locals bank
      | count >= 0 && count <= 63 = go ops (Wide (shiftR value (fromInteger count)) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, yBank) =
      go ops stack locals (n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

bitInputs :: [Word64]
bitInputs = nub ([0, 1, 7, 127, 128, 255, 256, 32767, 32768, 65535, 65536,
  2147483647, 2147483648, 4294967295, 4294967296,
  9223372036854775807, 9223372036854775808, 9223372036854775809,
  maxBound - 1, maxBound, 0x0123456789abcdef, 0xfedcba9876543210]
  ++ concat [[2 ^ bit, 2 ^ bit - 1] | bit <- [0 .. 63 :: Int]])

-- The machine Int64 input and narrowed Int result domains agree on the
-- declared 64-bit profile. Unbounded Integer modulo arithmetic defines the
-- sign-extension independently of host fromIntegral; Data.Int narrow types
-- cross-check the same mapping; Word64 preserves the physical bit image.
modelChecks :: Lane -> [(String, Bool)]
modelChecks lane =
  [ (laneOp lane ++ " Data.Int model agrees " ++ show bits, laneModel lane bits == laneRef lane bits)
  | bits <- bitInputs ]
  ++
  [ (laneOp lane ++ " bank bits narrow " ++ show bits, accepted (base lane) (\plan ->
    case runPlan plan (fromIntegral bits) of
      Right (result, untouched) -> toInteger result == laneRef lane bits && untouched == sentinel
      Left _ -> False)) | bits <- bitInputs ]

-- Wrong-bank/return/shift mutants must be observable. No source is rewritten:
-- these are deliberate in-memory physical unit mutants.
modelDiscriminationChecks :: Lane -> [(String, Bool)]
modelDiscriminationChecks lane = case project lane (base lane) of
  Left _ -> [(laneOp lane ++ " model mutant prerequisite", False)]
  Right plan ->
    [(laneOp lane ++ " model detects wrong input bank", detects (plan {pCode = wrongRead (pCode plan)}))
    ,(laneOp lane ++ " model detects collateral bank1 write", detects (plan {pCode = wrongWrite (pCode plan)}))
    ,(laneOp lane ++ " model detects non-RETURN2", detects (plan {pCode = map wrongStatus (pCode plan)}))
    ,(laneOp lane ++ " model detects logical second shift", detects (plan {pCode = map wrongShift (pCode plan)}))]
  where
    detects altered = any (\bits -> runPlan altered (fromIntegral bits)
      /= Right (fromInteger (laneRef lane bits), sentinel)) bitInputs
    wrongRead (entryLabel : OALoad 1 : OGetField : OLdcInt 0 : rest) =
      entryLabel : OALoad 1 : OGetField : OLdcInt 1 : rest
    wrongRead _ = []
    wrongWrite code = case reverse code of
      OIReturn : OLdcInt 2 : OLAStore : OLLoad 4 : OLdcInt 0 : rest ->
        reverse (OIReturn : OLdcInt 2 : OLAStore : OLLoad 4 : OLdcInt 1 : rest)
      _ -> []
    wrongStatus (OLdcInt 2) = OLdcInt 0
    wrongStatus other = other
    wrongShift OLShr = OLUShr
    wrongShift other = other

negativeDocuments :: Lane -> [(String, JVal)]
negativeDocuments lane =
  [ (laneOp lane ++ " nonobject", JNull)
  , (laneOp lane ++ " missing worker", JObj [("bindings", JArr [])])
  , (laneOp lane ++ " nonarray bindings", JObj [("bindings", selected)])
  , (laneOp lane ++ " nested is not top", JObj [("bindings", JArr [JObj [("body", selected)]])])
  , (laneOp lane ++ " ambiguous exact worker", JObj [("bindings", JArr [selected, selected])])
  , (laneOp lane ++ " ambiguous ordinal workers", JObj [("bindings", JArr [selected,
      alter [Key "binder", Key "id"] (put "ord" (JNum "1")) selected])])
  , (laneOp lane ++ " duplicate document key", duplicate "bindings" (JArr []) original)
  , (laneOp lane ++ " duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) original)
  , (laneOp lane ++ " duplicate formal id", alter formalPath (duplicate "id" local) original)
  , (laneOp lane ++ " duplicate binder id", alter (bindingPath ++ [Key "binder"]) (duplicate "id" (global lane)) original)
  , (laneOp lane ++ " duplicate rhs update", alter rhsPath (duplicate "update" (JStr "reentrant")) original)
  , (laneOp lane ++ " duplicate op result", alter bodyPath (duplicate "result_reps" (JArr [JStr "int"])) original)
  , (laneOp lane ++ " nonobject formal", alter formalPath (const JNull) original)
  , (laneOp lane ++ " nonobject operand", alter operandPath (const (JArr [])) original)
  , (laneOp lane ++ " nonobject op", alter (bodyPath ++ [Key "op"]) (const JNull) original)
  , (laneOp lane ++ " global field parent", alter (bindingPath ++ [Key "binder", Key "id"]) (put "parent" (JStr "T")) original)
  , (laneOp lane ++ " missing binder id", alter (bindingPath ++ [Key "binder"]) (dropKey "id") original)
  , (laneOp lane ++ " empty formal name", alter (formalPath ++ [Key "id"]) (put "name" (JStr "")) original)
  , (laneOp lane ++ " duplicate operand identity key", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) original)
  , (laneOp lane ++ " qualified formal", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) original)
  , (laneOp lane ++ " nonordinal formal", alter (formalPath ++ [Key "id"]) (dropKey "ord") original)
  , (laneOp lane ++ " no formal", alter rhsPath (put "args" (JArr [])) original)
  , (laneOp lane ++ " dummy second formal", alter rhsPath (put "args" (JArr [argument lane, argument lane])) original)
  , (laneOp lane ++ " capture", alter rhsPath (put "free" (JArr [local])) original)
  , (laneOp lane ++ " constructor rhs", alter rhsPath (put "kind" (JStr "con")) original)
  , (laneOp lane ++ " no input rep", alter formalPath (put "reps" (JArr [])) original)
  , (laneOp lane ++ " multiple input reps", alter formalPath (put "reps" (JArr [JStr "int", JStr "int"])) original)
  , (laneOp lane ++ " no output rep", alter rhsPath (put "type_reps" (JArr [])) original)
  , (laneOp lane ++ " multiple result reps", alter bodyPath (put "result_reps" (JArr [JStr "int", JStr "int"])) original)
  , (laneOp lane ++ " no operand", alter bodyPath (put "args" (JArr [])) original)
  , (laneOp lane ++ " two operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) original)
  , (laneOp lane ++ " literal operand", alter operandPath (const literal) original)
  , (laneOp lane ++ " literal plus variable", alter operandPath (put "lit" literal) original)
  , (laneOp lane ++ " operand extra key", alter operandPath (put "extra" (JBool True)) original)
  , (laneOp lane ++ " operand lacks ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") original)
  , (laneOp lane ++ " duplicate operation name", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr (laneOp lane))) original)
  , (laneOp lane ++ " foreign operation", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) original)
  , (laneOp lane ++ " unlifted top binder", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int"])) original)
  ]
  ++ [(laneOp lane ++ " missing rhs " ++ key, alter rhsPath (dropKey key) original)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [(laneOp lane ++ " missing body " ++ key, alter bodyPath (dropKey key) original)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [(laneOp lane ++ " update " ++ mode, alter rhsPath (put "update" (JStr mode)) original)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [(laneOp lane ++ " wrong formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) original)
      | rep <- filter (/= "int") ["lifted", "int64", "word", "word64", "int8", "word8", "addr", "void"]]
  ++ [(laneOp lane ++ " wrong rhs result " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= "int") ["lifted", "int64", "word", "word64", "void"]]
  ++ [(laneOp lane ++ " wrong op result " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) original)
      | rep <- filter (/= "int") ["lifted", "int64", "word", "word64", "void"]]
  ++ [(laneOp lane ++ " body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) original)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [(laneOp lane ++ " wrong original operation " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) original)
      | name <- filter (/= laneOp lane)
          ["narrow8Int#", "narrow16Int#", "narrow32Int#", "intToInt64#", "int64ToInt#",
           "word2Int#", "int2Word#", "+#", "-#", "*#", "not#", "negateInt#",
           "uncheckedIShiftL#", "uncheckedIShiftRA#", "chr#"]]
  ++ [(laneOp lane ++ " operand full identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"), ("parent", JStr "x")]]
  ++ [(laneOp lane ++ " formal identity " ++ key, alter (formalPath ++ [Key "id"]) (put key value) original)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("parent", JStr "x")]]
  ++ [(laneOp lane ++ " top identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) original)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [(laneOp lane ++ " malformed ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) original)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "٦"]]
  where
    original = base lane
    selected = entry lane
    literal = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "0")])]

parameterChecks :: Lane -> [(String, Bool)]
parameterChecks lane =
  [(laneOp lane ++ " bad method name " ++ show name, refused (call (wanted lane) (method {mName = name}) docHash sourceHash))
      | name <- ["", "b", "b-1", "bnotdigits", "b٦", "b1\n", "b00", "b01", "b2147483648"]]
  ++ [(laneOp lane ++ " bad owner", refused (call (wanted lane) (method {mOwner = "java/lang/Object"}) docHash sourceHash))
     ,(laneOp lane ++ " empty worker", refused (call ((wanted lane) {wwName = ""}) method docHash sourceHash))
     ,(laneOp lane ++ " wrong namespace", refused (call ((wanted lane) {wwNs = "d"}) method docHash sourceHash))
     ,(laneOp lane ++ " bad source hash", refused (call (wanted lane) method docHash "bad"))]
  ++ [(laneOp lane ++ " bad document hash " ++ show digest, refused (call (wanted lane) method digest sourceHash))
      | digest <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  where
    call want target digest source = laneProject lane want target digest source (base lane)

layoutChecks :: Lane -> [(String, Bool)]
layoutChecks lane = case project lane (base lane) of
  Left _ -> [(laneOp lane ++ " layout prerequisite", False)]
  Right plan ->
    [ (laneOp lane ++ " overlap refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
    , (laneOp lane ++ " split long refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong]})))
    , (laneOp lane ++ " upper half refuses", refused (validatePlan (plan {pCode = map (\instruction ->
        if instruction == OLLoad 2 then OLLoad 3 else instruction) (pCode plan)})))
    , (laneOp lane ++ " uninitialized input refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 2) (pCode plan)})))
    , (laneOp lane ++ " uninitialized result refuses", refused (validatePlan (plan {pCode = filter (/= OLStore 4) (pCode plan)})))
    , (laneOp lane ++ " first shift count removed refuses", refused (validatePlan (plan {pCode = filter (/= OLdcInt (laneShift lane)) (pCode plan)})))
    , (laneOp lane ++ " slot limit refuses", refused (validatePlan (plan {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , (laneOp lane ++ " instruction limit refuses", refused (validatePlan (plan {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    , (laneOp lane ++ " wrong slot type refuses", refused (validatePlan (plan {pSlots = [SlotDecl 2 2 TyInt, SlotDecl 4 2 TyLong]})))
    ]

-- Direct calls keep old source gates independent of parent route counts.
-- No old projector may claim an original narrow envelope merely because its
-- transport is also long; no sibling narrow lane may claim another width.
-- These are unit models, not captures.
crossChecks :: Lane -> [(String, Bool)]
crossChecks lane =
  [ (laneOp lane ++ " sibling " ++ laneOp other ++ " refuses", refused (laneProject other (wanted lane) method docHash sourceHash (base lane)))
  | other <- lanes, laneOp other /= laneOp lane ]
  ++
  [ (laneOp lane ++ " old IntToInt64 refuses", refused (projectIntToInt64Plan (wanted lane) method docHash sourceHash (base lane)))
  , (laneOp lane ++ " old LT refuses", refused (projectMvpWorker (wanted lane) binary docHash sourceHash (base lane)))
  , (laneOp lane ++ " old Eq refuses", refused (projectEqualWorker (wanted lane) binary docHash sourceHash (base lane)))
  , (laneOp lane ++ " narrow refuses IntToInt64 envelope", refused (project lane int64Doc)
      && case projectIntToInt64Plan (wanted lane) method docHash sourceHash int64Doc of
        Right int64Plan -> validatePlan int64Plan == Right ()
          && aGate (pAdmission int64Plan) == planGate
        Left _ -> False)
  ]
  ++
  [ (laneOp lane ++ " original sibling " ++ laneOp other ++ " retained", refused (laneProject lane (wanted other) method docHash sourceHash (base other))
      && case laneProject other (wanted other) method docHash sourceHash (base other) of
        Right siblingPlan -> validatePlan siblingPlan == Right ()
          && aGate (pAdmission siblingPlan) == planGateV12
        Left _ -> False)
  | other <- lanes, laneOp other /= laneOp lane ]
  where
    binary = MethodSpec (mOwner method) (mName method) 0 1
    int64Doc = alter formalPath (put "reps" (JArr [JStr "int64"]))
      (alter rhsPath (put "type_reps" (JArr [JStr "int64"]))
        (alter bodyPath (put "result_reps" (JArr [JStr "int64"]))
          (alter (bodyPath ++ [Key "op"]) (put "name" (JStr "intToInt64#")) (base lane)))

gateChecks :: Lane -> [(String, Bool)]
gateChecks lane = case project lane (base lane) of
  Left _ -> [(laneOp lane ++ " gate prerequisites", False)]
  Right plan ->
    [(laneOp lane ++ " v1.2 admission unchanged", aGate (pAdmission plan) == planGateV12 && roundTrip plan)
    ,(laneOp lane ++ " unknown gate refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aGate = "native-plan-v2"}})))
    ,(laneOp lane ++ " admission document mismatch refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aDocHash = sourceHash}})))
    ,(laneOp lane ++ " admission source mismatch refuses", refused (validatePlan (plan {pAdmission = (pAdmission plan) {aSrcHash = docHash}})))]

main :: IO ()
main = do
  let checks = concatMap (\lane -> positiveChecks lane ++ modelChecks lane
        ++ modelDiscriminationChecks lane
        ++ [(name, refused (project lane doc)) | (name, doc) <- negativeDocuments lane]
        ++ parameterChecks lane ++ layoutChecks lane ++ crossChecks lane ++ gateChecks lane) lanes
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("IntNarrowCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
