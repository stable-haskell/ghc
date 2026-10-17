-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Conditional pure Word# complement source/physical-plan checks.
-- Synthetic documents are NOT pinned captures or native differential evidence.
-- Actual direct not# shape qualification is BLOCKED until fresh capture.
-- Caller full canonical/schema/header/semantic validation stays a prerequisite.
-- The Integer bitwise oracle is independent of the emitted lsub arithmetic.
--
-- Future strict build: pinned GHC -Wall -Werror -hide-all-packages -package base
-- with -i plan-word-complement, plan-model, jstg-reader, jstg-lowerer and
-- worker-encoder. Existing bounded helper sandbox; no production wiring here.
module Main (main) where

import Data.Bits (xor)
import WordComplement (projectWordComplementPlan)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawComplement" "v"

method :: MethodRef
method = MethodRef "hs/main/Main" "b7"

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local, global, argument, operation, entry, base :: JVal
local = JObj [("entity", JStr "binding"), ("name", JStr "x"),
  ("ns", JStr "v"), ("ord", JNum "0")]
global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawComplement"), ("ns", JStr "v"), ("unit", JStr "main")]
argument = JObj [("id", local), ("reps", JArr [JStr "word"])]
operation = JObj [("e", JStr "op"), ("args", JArr [JObj [("var", local)]]),
  ("op", JObj [("k", JStr "primop"), ("name", JStr "not#")]),
  ("result_reps", JArr [JStr "word"])]
entry = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
      ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [argument]),
      ("body", operation), ("type_reps", JArr [JStr "word"])])]
base = JObj [("bindings", JArr [entry])]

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

project :: JVal -> Either String Plan
project = projectWordComplementPlan wanted method docHash sourceHash

refused :: Either String a -> Bool
refused (Left why) = not (null why)
refused (Right _) = False

accepted :: JVal -> (Plan -> Bool) -> Bool
accepted doc predicate = case project doc of
  Left _ -> False
  Right plan -> validatePlan plan == Right () && predicate plan

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

-- Exact unary ABI: no bank 1 access and no fictitious second formal.
expectedCode :: [Op]
expectedCode =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OLdcLong 0, OLLoad 2, OLSub, OLdcLong 1, OLSub, OLStore 4
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn ]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact 19-op unary method", accepted base (\plan -> pCode plan == expectedCode && length (pCode plan) == 19))
  , ("physical slots and reserved ABI", accepted base (\plan ->
      pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        && pReserved plan == exactReserved))
  , ("source document target and admission bindings", accepted base (\plan ->
      pDocHash plan == docHash && pSrcHash plan == sourceHash && pMethod plan == method
        && pWorker plan == WorkerIdent "main" "Main" "rawComplement" "v"
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
  , ("encode decode validate", accepted base roundTrip)
  , ("key order is irrelevant", accepted (reverseObjects base) roundTrip)
  , ("bind group selection", accepted (JObj [("bindings", JArr
      [JObj [("kind", JStr "bind"), ("rec", JBool False), ("binds", JArr [entry])]])]) roundTrip)
  , ("consistent renamed local", accepted (changeLocal "name" (JStr "renamed")) roundTrip)
  , ("bounded local ordinal", accepted (changeLocal "ord" (JNum "2147483647")) roundTrip)
  , ("internal global ordinal selectable", accepted
      (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
  ]
  where
    changeLocal key value =
      alter (formalPath ++ [Key "id"]) (put key value)
        (alter (operandPath ++ [Key "var"]) (put key value) base)
    reverseObjects (JObj fields) = JObj [(key, reverseObjects value) | (key, value) <- reverse fields]
    reverseObjects (JArr values) = JArr (map reverseObjects values)
    reverseObjects value = value

-- Interpret the emitted two-subtraction fragment with unbounded Integer
-- arithmetic and an explicit 64-bit modulus. Expected bits use XOR instead,
-- not this arithmetic or any Haskell/Java target implementation.
wordModulus, wordMask :: Integer
wordModulus = 18446744073709551616
wordMask = wordModulus - 1

modelResult :: Plan -> Integer -> Either String Integer
modelResult plan input = case drop 6 (pCode plan) of
  OLdcLong zero : OLLoad 2 : OLSub : OLdcLong one : OLSub : OLStore 4 : _ ->
    Right ((zero - input - one) `mod` wordModulus)
  _ -> Left "unexpected complement arithmetic fragment"

modelInputs :: [Integer]
modelInputs = [0, 1, wordMask, 9223372036854775808, 2, 7, 9, wordMask - 1,
  9223372036854775807, 9223372036854775809, 81985529216486895,
  18364758544493064720] ++ concat [[2 ^ bit, 2 ^ bit - 1] | bit <- [0 .. 63 :: Int]]

modelChecks :: [(String, Bool)]
modelChecks =
  [("independent 64-bit bitwise model " ++ show input,
      accepted base (\plan -> modelResult plan input == Right (wordMask `xor` input)))
  | input <- modelInputs]
  ++ [("complement is an involution " ++ show input,
      accepted base (\plan -> (modelResult plan input >>= modelResult plan) == Right input))
     | input <- [0, 1, wordMask, 9223372036854775808, 81985529216486895]]
  ++ [("minus-one mutation is discriminated", accepted base (\plan ->
      let wrong = plan {pCode = map (\op -> if op == OLdcLong 1 then OLdcLong 0 else op) (pCode plan)}
      in modelResult wrong 0 /= Right wordMask))]

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("non-object document", JNull)
  , ("missing binding", JObj [("bindings", JArr [])])
  , ("non-array bindings", JObj [("bindings", entry)])
  , ("nested binding is not top level", JObj [("bindings", JArr [JObj [("body", entry)]])])
  , ("ambiguous binding", JObj [("bindings", JArr [entry, entry])])
  , ("different ordinals still ambiguous selector", JObj [("bindings", JArr
      [entry, alter [Key "binder", Key "id"] (put "ord" (JNum "1")) entry])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate formal identity", alter formalPath (duplicate "id" local) base)
  , ("missing formal reps", alter formalPath (dropKey "reps") base)
  , ("duplicate formal reps", alter formalPath (duplicate "reps" (JArr [JStr "word"])) base)
  , ("duplicate operand identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("no formal", alter rhsPath (put "args" (JArr [])) base)
  , ("dummy second formal", alter rhsPath (put "args" (JArr [argument, argument])) base)
  , ("different unused second formal", alter rhsPath
      (put "args" (JArr [argument, alter [Key "id"] (put "name" (JStr "unused")) argument])) base)
  , ("capture", alter rhsPath (put "free" (JArr [local])) base)
  , ("constructor rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "word", JStr "word"])) base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "word", JStr "word"])) base)
  , ("no op operand", alter bodyPath (put "args" (JArr [])) base)
  , ("two op operands", alter bodyPath (put "args" (JArr [JObj [("var", local)], JObj [("var", local)]])) base)
  , ("literal operand", alter operandPath (const literalZero) base)
  , ("malformed literal is still not a formal", alter operandPath
      (const (JObj [("lit", JObj [("value", JNum "-1")])])) base)
  , ("literal and variable", alter operandPath (put "lit" (JObj [])) base)
  , ("operand extra key", alter operandPath (put "extra" (JBool True)) base)
  , ("operand missing ordinal", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "not#")) base)
  , ("foreign op", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "word"])) base)
  , ("input rewritten to binary subtraction", alter bodyPath
      (put "op" (JObj [("k", JStr "primop"), ("name", JStr "-#")])
        . put "args" (JArr [literalZero, JObj [("var", local)]])) base)
  ]
  ++ [("missing rhs " ++ key, alter rhsPath (dropKey key) base)
      | key <- ["kind", "update", "free", "args", "body", "type_reps"]]
  ++ [("missing body " ++ key, alter bodyPath (dropKey key) base)
      | key <- ["e", "op", "args", "result_reps"]]
  ++ [("update mode " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-entry", "jumped-to", "unknown"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word8", "word16", "word32", "word64", "int64", "addr", "void"]]
  ++ [("return rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word64", "int64", "addr", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "word64", "int64", "addr", "void"]]
  ++ [("body shape " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "let-no-escape", "app", "con", "lit", "tick"]]
  ++ [("unrelated primop " ++ name, alter (bodyPath ++ [Key "op"]) (put "name" (JStr name)) base)
      | name <- ["plusWord#", "minusWord#", "timesWord#", "notI#", "not64#", "notWord8#", "notWord16#", "notWord32#", "negateInt#", "xor#"]]
  ++ [("operand identity " ++ key, alter (operandPath ++ [Key "var"]) (put key value) base)
      | (key, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "d"), ("unit", JStr "other"), ("ord", JNum "1"),
          ("parent", JStr "other")]]
  ++ [("wanted identity " ++ key, alter (bindingPath ++ [Key "binder", Key "id"]) (put key (JStr "other")) base)
      | key <- ["entity", "module", "name", "ns", "unit"]]
  ++ [("formal ordinal " ++ show value, alter (formalPath ++ [Key "id"]) (put "ord" value) base)
      | value <- [JStr "0", JNum "-1", JNum "01", JNum "2147483648", JNum "1.0", JNum "", JNum "\x0661"]]
  where
    literalZero = JObj [("lit", JObj [("l", JStr "number"), ("type", JStr "word"), ("value", JStr "0")])]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [("method name " ++ show name, refused (projectWordComplementPlan wanted (method {mName = name}) docHash sourceHash base))
  | name <- ["", "b", "b-1", "bnotdigits", "b00", "b01", "b2147483648", "b\x0661", "b1\n"]]
  ++ [("bad owner", refused (projectWordComplementPlan wanted (method {mOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("empty identity", refused (projectWordComplementPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("wrong namespace", refused (projectWordComplementPlan (wanted {wwNs = "d"}) method docHash sourceHash base))
     ,("bad source hash", refused (projectWordComplementPlan wanted method docHash "bad" base))]
  ++ [("bad document hash " ++ show hash, refused (projectWordComplementPlan wanted method hash sourceHash base))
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

main :: IO ()
main = do
  let checks = positiveChecks ++ modelChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordComplementCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
