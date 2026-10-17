-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Conditional pure Word# equality source/physical-plan controls.
-- Synthetic documents omit the outer canonical/schema/header/semantic
-- prerequisite. They are NOT actual pinned captures or native oracles.
-- Fresh original direct eqWord#/neWord# envelopes remain a SHAPE BET.
--
-- Build later with pinned GHC -Wall -Werror -hide-all-packages -package base
-- and -i plan-word-equality, plan-model, jstg-reader, jstg-lowerer and
-- worker-encoder. Run only inside the existing bounded helper sandbox.
module Main (main) where

import Data.Int (Int64)
import Data.List (isInfixOf)
import WordEquality (projectWordEqualityPlan)
import Data.Word (Word64)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawEqW" "v"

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
  ("name", JStr "rawEqW"), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

entry :: String -> [JVal] -> JVal
entry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg first, arg second]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

document :: String -> [JVal] -> JVal
document operation operands = JObj [("bindings", JArr [entry operation operands])]

base :: JVal
base = document "eqWord#" [var first, var second]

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
project = projectWordEqualityPlan wanted method docHash sourceHash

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
expectedCode :: [Op] -> (String -> Op) -> Integer -> Integer -> [Op]
expectedCode loads branch taken fall =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4 ]
  ++ loads
  ++ [ OLCmp, branch "predicate_taken", OLdcLong fall, OLStore 6
     , OGoto "predicate_join", OLabel "predicate_taken" [0, 1, 2, 4]
     , OLdcLong taken, OLStore 6, OLabel "predicate_join" [0, 1, 2, 4, 6] ]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("physical " ++ name, accepted (document name [var first, var second])
      (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 4] OIfeq taken fall
        && length (pCode plan) == 29 && roundTrip plan))
  | (name, taken, fall) <- [("eqWord#", 1, 0), ("neWord#", 0, 1)] ]
  ++ [ ("source operand order " ++ name, accepted (document name [var second, var first])
          (\plan -> pCode plan == expectedCode [OLLoad 4, OLLoad 2] OIfeq taken fall))
     | (name, taken, fall) <- [("eqWord#", 1, 0), ("neWord#", 0, 1)] ]
  ++ [ ("same exact formal twice " ++ name, accepted (document name [var first, var first])
          (\plan -> pCode plan == expectedCode [OLLoad 2, OLLoad 2] OIfeq taken fall
            && modelResult plan 7 2 == Right taken))
     | (name, taken, fall) <- [("eqWord#", 1, 0), ("neWord#", 0, 1)] ]
  ++ [ ("slots admission and bindings", accepted base (\plan ->
          pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
          && pReserved plan == exactReserved && pDocHash plan == docHash && pSrcHash plan == sourceHash
          && pWorker plan == WorkerIdent "main" "Main" "rawEqW" "v"
          && pMethod plan == MethodRef "hs/main/Main" "b7"
          && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate))
     , ("bind group", accepted (JObj [("bindings", JArr
          [JObj [("kind", JStr "bind"), ("binds", JArr [entry "eqWord#" [var first, var second]])]])]) roundTrip)
     , ("same short name distinct ordinals", accepted sameName roundTrip)
     , ("global ordinal selected", accepted
          (alter (bindingPath ++ [Key "binder", Key "id"]) (put "ord" (JNum "7")) base) roundTrip)
     ]
  where
    sameName = alter (rhsPath ++ [Key "args", Index 1, Key "id"]) (const (local "x" "1"))
      (alter (bodyPath ++ [Key "args", Index 1, Key "var"]) (const (local "x" "1")) base)

-- Interpret ACTUAL emitted raw loads, signed lcmp and ifeq/long result arms.
-- Equality of signed bitcasts is independent of unsigned ordering. Expected
-- answers below use Word64 and Integer equality, not this physical model.
modelResult :: Plan -> Word64 -> Word64 -> Either String Integer
modelResult plan x y = case drop 11 (pCode plan) of
  left : right : OLCmp : OIfeq target : OLdcLong fall : OLStore 6 : OGoto join
    : OLabel taken _ : OLdcLong hit : OLStore 6 : OLabel joinName _ : _
      | join == joinName && target == taken -> do
          a <- resolve left
          b <- resolve right
          let comparison = if a < b then (-1) else if a > b then 1 else 0 :: Int
          Right (if comparison == 0 then hit else fall)
  _ -> Left "unexpected equality comparison fragment"
  where
    resolve :: Op -> Either String Int64
    resolve (OLLoad 2) = Right (fromIntegral x)
    resolve (OLLoad 4) = Right (fromIntegral y)
    resolve _ = Left "unexpected non-formal comparison leaf"

modelValues :: [Word64]
modelValues = [0, 1, 2, 7, 9, maxBound, maxBound - 1, 9223372036854775808,
  9223372036854775807, 9223372036854775809, 81985529216486895, 18364758544493064720]

truthChecks :: [(String, Bool)]
truthChecks =
  [ ("independent equality " ++ name ++ " " ++ show (x, y),
      accepted (document name [var first, var second]) (\plan ->
        let wordExpected = if predicate x y then 1 else 0
            integerExpected = if integerPredicate (toInteger x) (toInteger y) then 1 else 0
        in wordExpected == integerExpected && modelResult plan x y == Right wordExpected))
  | (name, predicate, integerPredicate) <- comparisons, x <- modelValues, y <- modelValues ]
  ++ [("arm polarity mutation " ++ name, accepted (document name [var first, var second]) (\plan ->
       let wrong = plan {pCode = map invertArm (pCode plan)}
       in modelResult wrong 0 0 /= modelResult plan 0 0
          && modelResult wrong 0 maxBound /= modelResult plan 0 maxBound))
      | name <- ["eqWord#", "neWord#"]]
  ++ [("signed-order branch is not equality", accepted base (\plan ->
       let wrong = plan {pCode = map (\op -> case op of
             OIfeq target -> OIflt target
             _ -> op) (pCode plan)}
       in refused (modelResult wrong 0 maxBound)))]
  where
    comparisons :: [(String, Word64 -> Word64 -> Bool, Integer -> Integer -> Bool)]
    comparisons = [("eqWord#", (==), (==)), ("neWord#", (/=), (/=))]
    invertArm (OLdcLong 0) = OLdcLong 1
    invertArm (OLdcLong 1) = OLdcLong 0
    invertArm op = op

negativeDocuments :: [(String, JVal)]
negativeDocuments =
  [ ("no top-level binding", JObj [("bindings", JArr [])])
  , ("ambiguous top-level binding", JObj [("bindings", JArr
      [entry "eqWord#" [var first, var second], entry "neWord#" [var first, var second]])])
  , ("nested binding cannot select", JObj [("bindings", JArr
      [JObj [("body", entry "eqWord#" [var first, var second])]])])
  , ("duplicate document key", duplicate "bindings" (JArr []) base)
  , ("duplicate binding rhs", alter bindingPath (duplicate "rhs" (JObj [])) base)
  , ("duplicate identity field", alter (operandPath ++ [Key "var"]) (duplicate "name" (JStr "x")) base)
  , ("unknown identity field", alter (operandPath ++ [Key "var"]) (put "parent" (JStr "decoy")) base)
  , ("duplicate formal identities", alter (rhsPath ++ [Key "args", Index 1]) (const (arg first)) base)
  , ("formal is qualified", alter (formalPath ++ [Key "id"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("formal ordinal missing", alter (formalPath ++ [Key "id"]) (dropKey "ord") base)
  , ("formal ordinal string", alter (formalPath ++ [Key "id"]) (put "ord" (JStr "0")) base)
  , ("missing formal representation", alter formalPath (dropKey "reps") base)
  , ("duplicate formal representation", alter formalPath (duplicate "reps" (JArr [JStr "word"])) base)
  , ("operand ordinal missing", alter (operandPath ++ [Key "var"]) (dropKey "ord") base)
  , ("fully qualified operand decoy", alter (operandPath ++ [Key "var"])
      (put "unit" (JStr "main") . put "module" (JStr "Main")) base)
  , ("operand has var and lit", alter operandPath (put "lit" (JObj [])) base)
  , ("operand has extra field", alter operandPath (put "extra" (JBool True)) base)
  , ("empty operand", alter operandPath (const (JObj [])) base)
  , ("missing operation", alter bodyPath (dropKey "op") base)
  , ("duplicate operation field", alter (bodyPath ++ [Key "op"]) (duplicate "name" (JStr "+#")) base)
  , ("non-primop", alter (bodyPath ++ [Key "op"]) (put "k" (JStr "foreign")) base)
  , ("one operation argument", alter bodyPath (put "args" (JArr [var first])) base)
  , ("three operation arguments", alter bodyPath (put "args" (JArr [var first, var second, lit "1"])) base)
  , ("one formal", alter rhsPath (put "args" (JArr [arg first])) base)
  , ("three formals", alter rhsPath (put "args" (JArr [arg first, arg second, arg (local "z" "0")])) base)
  , ("capture", alter rhsPath (put "free" (JArr [first])) base)
  , ("non-closure rhs", alter rhsPath (put "kind" (JStr "con")) base)
  , ("missing update", alter rhsPath (dropKey "update") base)
  , ("malformed update", alter rhsPath (put "update" (JBool True)) base)
  , ("top binder raw rep", alter (bindingPath ++ [Key "binder"]) (put "reps" (JArr [JStr "int"])) base)
  , ("zero-width formal", alter formalPath (put "reps" (JArr [])) base)
  , ("multi-rep formal", alter formalPath (put "reps" (JArr [JStr "word", JStr "word"])) base)
  , ("zero-width return", alter rhsPath (put "type_reps" (JArr [])) base)
  , ("missing return representation", alter rhsPath (dropKey "type_reps") base)
  , ("missing op result representation", alter bodyPath (dropKey "result_reps") base)
  , ("multi-rep op result", alter bodyPath (put "result_reps" (JArr [JStr "int", JStr "int"])) base)
  , ("missing free-variable annotation", alter rhsPath (dropKey "free") base)
  ]
  ++ [("operand identity " ++ name, alter (operandPath ++ [Key "var"]) (put name value) base)
      | (name, value) <- [("entity", JStr "constructor"), ("module", JStr "Other"),
          ("name", JStr "other"), ("ns", JStr "c"), ("unit", JStr "other"), ("ord", JNum "1")]]
  ++ [("wanted binding " ++ name, alter (bindingPath ++ [Key "binder", Key "id"]) (put name (JStr "other")) base)
      | name <- ["unit", "module", "name", "ns", "entity"]]
  ++ [("formal rep " ++ rep, alter formalPath (put "reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "int", "int32", "int64", "word8", "word16", "word32", "word64", "addr", "void"]]
  ++ [("result rep " ++ rep, alter rhsPath (put "type_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "word64", "int64", "addr", "void"]]
  ++ [("op result rep " ++ rep, alter bodyPath (put "result_reps" (JArr [JStr rep])) base)
      | rep <- ["lifted", "word", "word64", "int64", "addr", "void"]]
  ++ [("update " ++ mode, alter rhsPath (put "update" (JStr mode)) base)
      | mode <- ["updatable", "single-shot", "unknown"]]
  ++ [("body " ++ tag, alter bodyPath (put "e" (JStr tag)) base)
      | tag <- ["case", "let", "app", "lit", "let-no-escape", "tick"]]
  ++ [("unsupported op " ++ operation, alter (bodyPath ++ [Key "op"]) (put "name" (JStr operation)) base)
      | operation <- ["+#", "-#", "*#", "==#", "/=#", "plusWord#", "not#", "ltWord#", "leWord#", "gtWord#", "geWord#", "eqWord64#", "neWord64#"]]
  ++ [("bad ordinal " ++ ordinal, alter (formalPath ++ [Key "id"]) (put "ord" (JNum ordinal)) base)
      | ordinal <- ["-1", "01", "2147483648", "1.0", ""]]
  ++ [("malformed literal " ++ show digits, document "eqWord#" [var first, lit digits])
      | digits <- ["", "-", "+1", "01", "-0", "1 ", " 1", "1.0", "1e2", "--1", "1-2",
          "9223372036854775808", "-9223372036854775809", replicate 100 '9', "\x0661"]]
  ++ [("literal type " ++ rep, document "eqWord#" [var first,
        alter [Key "lit"] (put "type" (JStr rep)) (lit "1")])
      | rep <- ["word", "int64", "float", "char"]]
  ++ [("literal " ++ label, document "eqWord#" [var first, value])
      | (label, value) <-
          [("numeric JSON value", alter [Key "lit"] (put "value" (JNum "1")) (lit "1"))
          ,("extra field", alter [Key "lit"] (put "extra" (JBool True)) (lit "1"))
          ,("duplicate value", alter [Key "lit"] (duplicate "value" (JStr "2")) (lit "1"))
          ,("wrong tag", alter [Key "lit"] (put "l" (JStr "char")) (lit "1"))]]
  ++ [("coherent other-representation lane " ++ operation,
        alter rhsPath (put "args" (JArr
          [put "reps" (JArr [JStr rep]) (arg first),
           put "reps" (JArr [JStr rep]) (arg second)]))
          (document operation [var first, var second]))
      | (rep, operation) <- [("int", "==#"), ("int", "/=#"),
          ("word64", "eqWord64#"), ("word64", "neWord64#")]]

parameterChecks :: [(String, Bool)]
parameterChecks =
  [ ("bank mapping " ++ show (x, y), refused
      (projectWordEqualityPlan wanted (method {msBankX = x, msBankY = y}) docHash sourceHash base))
  | (x, y) <- [(-1, 1), (0, -1), (1, 0), (0, 0), (1, 1), (0, 2), (2147483648, 1)] ]
  ++ [("bad doc hash " ++ show hash, refused
        (projectWordEqualityPlan wanted method hash sourceHash base))
      | hash <- ["", replicate 63 'a', replicate 65 'a', replicate 64 'z']]
  ++ [("bad source hash", refused (projectWordEqualityPlan wanted method docHash "not-a-hash" base))
     ,("bad method name", refused (projectWordEqualityPlan wanted (method {msName = "bnotdigits"}) docHash sourceHash base))
     ,("bad owner shape", refused (projectWordEqualityPlan wanted (method {msOwner = "java/lang/Object"}) docHash sourceHash base))
     ,("unknown namespace", refused (projectWordEqualityPlan (wanted {wwNs = "c"}) method docHash sourceHash base))
     ,("empty wanted identity", refused (projectWordEqualityPlan (wanted {wwName = ""}) method docHash sourceHash base))
     ,("case diagnostic", containsRefusal "not a direct op" (project (alter bodyPath (put "e" (JStr "case")) base)))
     ]
  ++ [("noncanonical method " ++ name, refused
        (projectWordEqualityPlan wanted (method {msName = name}) docHash sourceHash base))
      | name <- ["b", "b-1", "b00", "b01", "b2147483648", "b\x0661"]]

layoutChecks :: [(String, Bool)]
layoutChecks = case project base of
  Left _ -> [("layout prerequisites", False)]
  Right plan ->
    [ ("overlap refuses", refused (validatePlan (plan
        {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong, SlotDecl 6 2 TyLong]})))
    , ("slot limit refuses", refused (validatePlan (plan
        {pSlots = pSlots plan ++ [SlotDecl 16 2 TyLong]})))
    , ("category-two split refuses", refused (validatePlan (plan
        {pSlots = [SlotDecl 2 1 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]})))
    , ("upper-half local load refuses", refused (validatePlan (plan
        {pCode = map (\operation -> if operation == OLLoad 2 then OLLoad 3 else operation) (pCode plan)})))
    , ("uninitialized result refuses", refused (validatePlan (plan
        {pCode = filter (/= OLStore 6) (pCode plan)})))
    , ("taken label cannot claim result initialized", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OLabel "predicate_taken" _ -> OLabel "predicate_taken" [0, 1, 2, 4, 6]
          _ -> operation) (pCode plan)})))
    , ("join must carry initialized result", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OLabel "predicate_join" _ -> OLabel "predicate_join" [0, 1, 2, 4]
          _ -> operation) (pCode plan)})))
    , ("backward branch refuses", refused (validatePlan (plan
        {pCode = map (\operation -> case operation of
          OGoto _ -> OGoto "entry"
          _ -> operation) (pCode plan)})))
    , ("lcmp must be immediately consumed", refused (validatePlan (plan
        {pCode = concatMap (\operation -> if operation == OLCmp then [OLCmp, OLdcInt 0] else [operation]) (pCode plan)})))
    , ("instruction limit refuses", refused (validatePlan (plan
        {pCode = pCode plan ++ replicate limitMaxInstructions OIReturn})))
    ]

main :: IO ()
main = do
  let checks = positiveChecks
        ++ [(name, refused (project doc)) | (name, doc) <- negativeDocuments]
        ++ truthChecks ++ parameterChecks ++ layoutChecks
      failures = [name | (name, passed) <- checks, not passed]
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  if null failures
    then putStrLn ("WordEqualityCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
