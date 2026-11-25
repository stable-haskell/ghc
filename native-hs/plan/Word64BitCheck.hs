-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused Word64-bit source/physical-plan tests for ADR0027 v1.1.
-- Synthetic unit documents are NOT captured frontend output or native
-- differential evidence. Caller full document/hash/target preconditions stay.
-- Actual direct fixture capture and native/planned-JAR execution are UNRUN.
-- Word64 Data.Bits interprets physical ops; an independent per-bit Integer
-- model (mod 2^64) defines expected bits. No expected program stdout is
-- stored here.
-- Strict build: pinned GHC -Wall -Werror, base, existing family/module paths.
module Main (main) where

import Data.Bits ((.&.), (.|.), xor)
import Data.List (isInfixOf)
import Data.Word (Word64)
import EqualProject (projectEqualWorker)
import IntArithmetic (projectArithmeticPlan)
import Word64Arithmetic (projectWord64ArithmeticPlan)
import Word64Bit (projectWord64BitPlan)
import WordBit (projectWordBitPlan)
import WordProject (projectWordPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..), projectMvpWorker)
import PlanLower (emitAdmission)
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawAndWord64" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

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
  ("name", JStr "rawAndWord64"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word64"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word64"])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first, arg second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word64"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word64"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "or64#" [var first, var second]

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
project = projectWord64BitPlan wanted method docHash sourceHash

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
-- 0/1 bank inputs, cat-2 local intervals, result bank0 and explicit RETURN.
expectedCode :: [Op] -> Op -> [Op]
expectedCode loads operation =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4 ]
  ++ loads ++ [operation, OLStore 6]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("physical " ++ name, accepted (document name [var first, var second])
      (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 4] operation
        && length (pCode plan) == 22 && roundTrip plan))
  | (name, operation) <- [("and64#", OLAnd), ("or64#", OLOr), ("xor64#", OLXor)] ]
  ++ [ ("distinct full identities may share ordinal", accepted base roundTrip)
     , ("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawAndWord64" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV11))
     , ("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry "or64#" [var first, var second]])]])]) roundTrip)
     , ("same short name distinct ordinals", accepted sameName roundTrip)
     , ("key order irrelevant", accepted (reverseObjects base) roundTrip)
     , ("largest formal ordinal", accepted (alter (formalPath ++ [Key "id"])
          (put "ord" (JNum "2147483647"))
          (alter (operandPath ++ [Key "var"]) (put "ord" (JNum "2147483647")) base)) roundTrip)
     , ("global ordinal preserved at selection", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ]
  where
    sameName = alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "x" "1"))
      (alter (bodyPath ++ [Key "args", Index 1, Key "var"]) (const (local "x" "1")) base)

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("swapped formals", document "or64#" [var second, var first])
  , ("same first formal/dead second", document "and64#" [var first, var first])
  , ("same second formal/dead first", document "xor64#" [var second, var second])
  , ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "or64#" [var first, var second], entry "and64#" [var first, var second]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "or64#" [var first, var second])]])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("unknown identity field", alter (operandPath ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
  , ("duplicate formal identities", alter (rhsPath ++ [Key "args", Index 1]) (const (arg first)) base)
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
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "and64#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("one formal", alter rhsPath (put "args" (JArr [arg first])) base)
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "0")])) base)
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
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "word8", "word32", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick", "con"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["plusWord64#", "subWord64#", "timesWord64#", "and#", "or#", "xor#", "not64#", "plusWord#", "word64ToInt64#", "int64ToWord64#", "ltWord64#", "uncheckedShiftL64#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("word64 literal refuses " ++ digits, document "and64#" [var first, lit digits])
      | digits <- ["0", "1", "18446744073709551615"]]
  ++ [("literal in first operand", document "or64#" [lit "1", var second])
     ,("Int64# literal is not a word64 formal", document "and64#" [var first,
        alter [Key "lit"] (put "type" (JStr "int64")) (lit "1")])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [ ("bank mapping " ++ show (x, y), refused
      (projectWord64BitPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)] ]
  ++ [("bad doc hash " ++ show hash, refused
        (projectWord64BitPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectWord64BitPlan wanted method docHash "not-a-hash" base))
     ,("bad method name", refused (projectWord64BitPlan wanted (method {msName = "bnotdigits"}) docHash sourceHash base))
     ,("bad owner shape", refused (projectWord64BitPlan wanted (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("unknown namespace", refused (projectWord64BitPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectWord64BitPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ]

layoutChecks :: [(String, Bool)]
layoutChecks = concat [checks name | (name, _) <- operations]
  where
    checks name = case project (document name [var first, var second]) of
      Left _ -> [("layout prerequisites", False)]
      Right plan ->
        [ (name ++ " overlap refuses", refused (validatePlan (plan
          {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
        , (name ++ " slot limit refuses", refused (validatePlan (plan
          {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
        , (name ++ " category-two split refuses", refused (validatePlan (plan
          {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]})))
        , (name ++ " upper-half local load refuses", refused (validatePlan (plan
          {pCode = map (\operation -> if operation == OLLoad 2 then OLLoad 3 else operation) (pCode plan)})))
        , (name ++ " uninitialized result refuses", refused (validatePlan (plan
          {pCode = filter (/= OLStore 6) (pCode plan)})))
        , (name ++ " instruction limit refuses", refused (validatePlan (plan
          {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
        , (name ++ " LONG underflow refuses", refused (validatePlan (plan
            {pCode = filter (/= OLLoad 4) (pCode plan)})))
        , (name ++ " INT operand refuses", refused (validatePlan (plan
            {pCode = map (\instruction -> if instruction == OLLoad 2 then OLdcInt 0 else instruction) (pCode plan)})))
        , (name ++ " REF operand refuses", refused (validatePlan (plan
            {pCode = map (\instruction -> if instruction == OLLoad 2 then OALoad 1 else instruction) (pCode plan)})))
        ]

-- An independent small physical-op interpreter exercises the emitted bank
-- and local traffic. Bitwise operations use Word64 Data.Bits; expectations
-- below use per-bit Integer arithmetic (mod 2^64), not a stored
-- Haskell/JVM stdout oracle.
data Value = FiberValue | BankValue | Small Integer | Wide Word64
  deriving (Eq, Show)

runPlan :: Plan -> Word64 -> Word64 -> Either String (Word64, Word64)
runPlan plan x y = go (pCode plan) [] [] (x, y)
  where
    go :: [Op] -> [Value] -> [(Int, Word64)] -> (Word64, Word64)
       -> Either String (Word64, Word64)
    go (OLabel _ _ : ops) stack locals bank = go ops stack locals bank
    go (OALoad 1 : ops) stack locals bank = go ops (FiberValue : stack) locals bank
    go (OGetField : ops) (FiberValue : stack) locals bank = go ops (BankValue : stack) locals bank
    go (OLdcInt n : ops) stack locals bank = go ops (Small n : stack) locals bank
    go (OLALoad : ops) (Small n : BankValue : stack) locals bank
      | n == 0 = go ops (Wide (fst bank) : stack) locals bank
      | n == 1 = go ops (Wide (snd bank) : stack) locals bank
    go (OLStore slot : ops) (Wide n : stack) locals bank =
      go ops stack ((slot, n) : filter ((/= slot) . fst) locals) bank
    go (OLLoad slot : ops) stack locals bank = case lookup slot locals of
      Nothing -> Left "read before local initialization"
      Just n -> go ops (Wide n : stack) locals bank
    go (OLAnd : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l .&. r) : stack) locals bank
    go (OLOr : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l .|. r) : stack) locals bank
    go (OLXor : ops) (Wide r : Wide l : stack) locals bank = go ops (Wide (l `xor` r) : stack) locals bank
    go (OLAStore : ops) (Wide n : Small 0 : BankValue : stack) locals (_, yBank) =
      go ops stack locals (n, yBank)
    go [OIReturn] [Small 2] _ bank = Right bank
    go _ _ _ _ = Left "unsupported or malformed physical ABI sequence"

reverseObjects :: JVal -> JVal
reverseObjects (JObj fields) = JObj (reverse [(key, reverseObjects value) | (key, value) <- fields])
reverseObjects (JArr values) = JArr (map reverseObjects values)
reverseObjects value = value

operations :: [(String, Op)]
operations = [("and64#", OLAnd), ("or64#", OLOr), ("xor64#", OLXor)]

edgeWords :: [Word64]
edgeWords = [0, 1, 2, 3, 7, 13, 21, 9223372036854775807,
  9223372036854775808, 9223372036854775809, maxBound - 1, maxBound,
  0xaaaaaaaaaaaaaaaa, 0x5555555555555555, 0x0123456789abcdef, 0xfedcba9876543210]

-- No bitwise operation in this reference: decompose unsigned Integers by
-- division/parity, combine truth bits, and sum their place values (mod 2^64
-- by construction, since only bits 0..63 are summed).
referenceBits :: String -> Integer -> Integer -> Either String Integer
referenceBits name x y = do
  relation <- case name of
    "and64#" -> Right (&&)
    "or64#" -> Right (||)
    "xor64#" -> Right (/=)
    _ -> Left "unknown reference operation"
  let bitAt number bit = odd (number `div` (2 ^ bit))
  Right (sum [2 ^ bit | bit <- [0 .. 63 :: Int], relation (bitAt x bit) (bitAt y bit)])

modelChecks :: [(String, Bool)]
modelChecks =
  [("bit model " ++ name ++ " inputs " ++ show (x, y),
    accepted (document name [var first, var second]) (\plan ->
      pCode plan == expectedCode [OLLoad 2, OLLoad 4] physical
        && case referenceBits name (toInteger x) (toInteger y) of
          Right expected -> runPlan plan x y == Right (fromInteger expected, y)
          Left _ -> False))
  | (name, physical) <- operations, x <- edgeWords, y <- edgeWords]
  ++ [ ("adr27 and 21&13=5", accepted (document "and64#" [var first, var second])
          (\plan -> runPlan plan 21 13 == Right (5, 13)))
     , ("adr27 or 21|13=29", accepted (document "or64#" [var first, var second])
          (\plan -> runPlan plan 21 13 == Right (29, 13)))
     , ("adr27 xor 21^13=24", accepted (document "xor64#" [var first, var second])
          (\plan -> runPlan plan 21 13 == Right (24, 13)))
     , ("edge zero", accepted (document "and64#" [var first, var second])
          (\plan -> runPlan plan 0 0 == Right (0, 0)))
     , ("edge maxBound", accepted (document "or64#" [var first, var second])
          (\plan -> runPlan plan maxBound maxBound == Right (maxBound, maxBound)))
     , ("edge high-bit 2^63", accepted (document "xor64#" [var first, var second])
          (\plan -> runPlan plan 9223372036854775808 9223372036854775808 == Right (0, 9223372036854775808)))
     ]

-- Preserve the exact per-gate distinction at BOTH raw decode and typed use;
-- manually changing only the gate cannot turn a v1 plan into bitwise support.
gateChecks :: [(String, Bool)]
gateChecks = concat
  [case project (document name [var first, var second]) of
    Left _ -> [(name ++ " gate prerequisites", False)]
    Right plan ->
      let withGate gate = plan {pAdmission = (pAdmission plan) {aGate = gate}}
          decode = parseJson . encodePlan
          raw gate = decode (withGate gate) >>= decodePlan
          wire = case physical of
            OLAnd -> "land"
            OLOr -> "lor"
            OLXor -> "lxor"
            _ -> "unsupported"
      in [(name ++ " v1.1 explicit gate", aGate (pAdmission plan) == planGateV11 && roundTrip plan)
         ,(name ++ " v1 typed refusal", refused (validatePlan (withGate planGate)))
         ,(name ++ " v1 raw unknown op", raw planGate == Left ("unknown op: " ++ wire))
         ,(name ++ " future typed refusal", refused (validatePlan (withGate "native-plan-v2")))
         ,(name ++ " future raw unknown op", raw "native-plan-v2" == Left ("unknown op: " ++ wire))
         ,(name ++ " old-only v1.1 retained", let oldOnly = plan {pCode = map (\instruction -> if instruction == physical then OLAdd else instruction) (pCode plan)}
            in validatePlan oldOnly == Right () && roundTrip oldOnly && aGate (pAdmission oldOnly) == planGateV11)
         ]
  | (name, physical) <- operations]
  ++ [("old admission emitter remains v1", emitAdmission worker docHash sourceHash
        == Right (Admission worker docHash sourceHash planGate))]
  where
    worker = WorkerIdent "main" "Main" "rawAndWord64" "v"

-- Direct old-projector calls stay a stable disjointness test after parent
-- routing gains the new lane. None of these are replaced with a router flag.
crossChecks :: [(String, Bool)]
crossChecks = concat [checks name | (name, _) <- operations]
  ++ [("old Word64 arithmetic retains v1 gate", case projectWord64ArithmeticPlan wanted method docHash sourceHash
          (document "plusWord64#" [var first, var second]) of
        Right plan -> aGate (pAdmission plan) == planGate && validatePlan plan == Right ()
        Left _ -> False)]
  where
    checks name =
      let doc = document name [var first, var second]
          tag label value = (name ++ " old " ++ label ++ " refuses", value)
      in [tag "Mvp" (refused (projectMvpWorker wanted method docHash sourceHash doc))
         ,tag "Eq" (refused (projectEqualWorker wanted method docHash sourceHash doc))
         ,tag "Arithmetic" (refused (projectArithmeticPlan wanted method docHash sourceHash doc))
         ,tag "Word" (refused (projectWordPlan wanted method docHash sourceHash doc))
         ,tag "WordBit" (refused (projectWordBitPlan wanted method docHash sourceHash doc))
         ,tag "Word64Arithmetic" (refused (projectWord64ArithmeticPlan wanted method docHash sourceHash doc))]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks ++ modelChecks ++ gateChecks ++ crossChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("Word64BitCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
